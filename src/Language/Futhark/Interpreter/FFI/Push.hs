module Language.Futhark.Interpreter.FFI.Push
  ( put,
    putArgs,
    get,
    hasLazy,
    getLazy,
    lazyGet,
    lazyResult,
    ResShape (..),
    resultShape,
  )
where

import Control.Monad (zipWithM)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.State (evalStateT, gets, lift, modify)
import Data.Array qualified as A
import Data.Map qualified as M
import Data.Text qualified as T
import Futhark.Data qualified as D
import Language.Futhark.Interpreter.FFI.ServerM
import Language.Futhark.Interpreter.Values qualified as I
import Language.Futhark.Syntax (Int64, Name, nameToString)

toArray :: [a] -> A.Array Int a
toArray vs = A.listArray (0, length vs - 1) vs

get :: I.ValueShape -> ValueRef -> ServerM (I.Value m)
get I.ShapeLeaf vr = I.ValuePrim <$> getPrim vr
get rshp@(I.ShapeDim {}) vr
  | primArray rshp =
      -- Retrieving the array in one go is much faster than element by
      -- element.
      maybe (getArray rshp) (pure . I.fromDataValue) =<< getData vr
  | I.ShapeRecord fs <- elemOf rshp,
    M.null fs =
      -- Units have no contents
      pure $ zipFields rshp []
  | I.ShapeRecord _ <- elemOf rshp = do
      -- Unzip on the server, so fields are fetched in bulk
      fts <- fieldOrder =<< elemType =<< vtype vr
      vrs <- unzipArray vr $ length fts

      fvs <- zipWithM (\(fn, _) fvr -> (fn,) <$> get (fieldShape fn rshp) fvr) fts vrs
      pure $ zipFields rshp fvs
  | otherwise = getArray rshp
  where
    primArray (I.ShapeDim _ shp) = primArray shp
    primArray I.ShapeLeaf = True
    primArray _ = False
    getArray :: I.ValueShape -> ServerM (I.Value m)
    getArray shp = getArray' shp []
    getArray' :: I.ValueShape -> [Int64] -> ServerM (I.Value m)
    getArray' shp@(I.ShapeDim n cshp) is = I.ValueArray shp . toArray <$> mapM (getArray' cshp . (: is)) [0 .. n - 1]
    getArray' cshp is = index (reverse is) vr >>= get cshp
get (I.ShapeRecord sm) vr =
  I.ValueRecord
    <$> sequence (M.mapWithKey (\fn cshp -> project vr fn >>= get cshp) sm)
get (I.ShapeSum sm) vr = getSum get sm vr

-- | Get a sum, using the given function for each part of its payload.
getSum ::
  (I.ValueShape -> ValueRef -> ServerM (I.Value m)) ->
  M.Map Name [I.ValueShape] ->
  ValueRef ->
  ServerM (I.Value m)
getSum f sm vr = do
  (vn, vrs) <- destruct vr
  shps <- throwNothing ("Invalid variant " ++ nameToString vn ++ " in shape " ++ show sm ++ ".") $ M.lookup vn sm
  I.ValueSum (I.ShapeSum sm) vn <$> zipWithM f shps vrs

-- | Does this value contain any references to values residing on a server?
hasLazy :: I.Value m -> Bool
hasLazy I.ValueLazyFFI {} = True
hasLazy (I.ValueArray _ arr) = any hasLazy $ A.elems arr
hasLazy (I.ValueRecord fs) = any hasLazy fs
hasLazy (I.ValueSum _ _ vs) = any hasLazy vs
hasLazy _ = False

-- | Get all the values residing on the server. The resulting 'I.Value' has no
-- 'I.ValueLazyFFI' in it.
-- Each server array is retrieved at most once.
getLazy :: I.Value a -> ServerM (I.Value a)
getLazy v0 = evalStateT (go v0) M.empty
  where
    go (I.ValueArray shp arr) = I.ValueArray shp <$> mapM go arr
    go (I.ValueRecord m) = I.ValueRecord <$> mapM go m
    go (I.ValueSum shp vn vs) = I.ValueSum shp vn <$> mapM go vs
    go (I.ValueLazyFFI shp r os) = do
      vn <- lift $ varName r
      v <- maybe (fetch vn) pure =<< gets (M.lookup vn)
      pure $ foldl (\(I.ValueArray _ a) i -> a A.! fromIntegral i) v $ reverse os
      where
        fetch vn = do
          v <- lift $ get shp r
          modify $ M.insert vn v
          pure v
    go v = pure v

-- | As 'get', but arrays, including those in records and sums, are left on the
-- server.
lazyGet :: I.ValueShape -> ValueRef -> ServerM (I.Value m)
lazyGet shp@(I.ShapeDim {}) vr = pure $ I.ValueLazyFFI shp vr []
lazyGet (I.ShapeRecord sm) vr =
  I.ValueRecord
    <$> sequence (M.mapWithKey (\fn cshp -> project vr fn >>= lazyGet cshp) sm)
lazyGet (I.ShapeSum sm) vr = getSum lazyGet sm vr
lazyGet I.ShapeLeaf vr = get I.ShapeLeaf vr

lazyResult :: ResShape -> ValueRef -> ServerM (I.Value m)
lazyResult (ResRecord fs) vr =
  I.ValueRecord <$> M.traverseWithKey (\fn rshp -> lazyResult rshp =<< project vr fn) fs
lazyResult (ResSum cs) vr = do
  (vn, vrs) <- destruct vr
  rshps <- throwNothing ("Unexpected variant " ++ nameToString vn ++ ".") $ M.lookup vn cs
  shps <- zipWithM resultShape rshps vrs

  I.ValueSum (I.ShapeSum (M.singleton vn shps)) vn <$> zipWithM lazyGet shps vrs
lazyResult rshp vr = flip lazyGet vr =<< resultShape rshp vr

-- | Put these values on the server as the arguments of the given entry point.
putArgs :: Name -> [I.Value m] -> ServerM [ValueRef]
putArgs fn vs = do
  ts <- consumedInputs fn
  zipWithM putArg ts vs
  where
    -- Push consumed arguments as fresh copies
    putArg (True, t) v | hasLazy v = put t =<< getLazy v
    -- Otherwise, push normally
    putArg (_, t) v = put t v

put :: TypeName -> I.Value m -> ServerM ValueRef
put _ (I.ValuePrim p) = putPrim p
put tn pv@(I.ValueArray shp _)
  -- TODO: array elements residing on the server currently have to be fetched
  -- first, but this could be optimised further.
  | hasLazy pv = put tn =<< getLazy pv
  | otherwise = do
      et <- elemType tn
      let es = flatten pv
          putElems
            | null es, any (/= 0) (elemOf shp) = losesSize
            | otherwise = mapM (put et) es >>= mkArray tn (dims shp)

      case primArrayData et (dims shp) =<< mapM primOf es of
        -- Arrays of primitives
        Just d
          | D.valueTypeTextNoDims (D.valueType d) == tn -> putData d
        _
          -- Arrays of records
          | I.ShapeRecord _ <- elemOf shp ->
              putRecArray et (length (dims shp)) `catchError` const putElems
          | otherwise -> putElems
  where
    putRecArray et r = do
      fts <- fieldOrder et
      vrs <- mapM (\(fn, ft) -> put (T.replicate r "[]" <> ft) (projectField fn pv)) fts
      zipArrays tn vrs
    
    flatten :: I.Value m -> [I.Value m]
    flatten (I.ValueArray _ a) = concatMap flatten $ A.elems a
    flatten v = [v]

    primOf (I.ValuePrim p) = Just p
    primOf _ = Nothing

    dims :: I.ValueShape -> [Int64]
    dims (I.ShapeDim n cshp) = n : dims cshp
    dims _ = []
put tn (I.ValueRecord vm) = do
  fm <- M.fromList <$> fieldOrder tn
  vrm <- sequence $ M.intersectionWith put fm vm
  mkRecord tn vrm
put _ (I.ValueSum (I.ShapeSum cs) vn _)
  | any (any (any (/= 0))) (M.delete vn cs) = losesSize
put tn (I.ValueSum _ vn vs) = do
  vts <-
    throwNothing ("Invalid variant " ++ nameToString vn ++ " in type " ++ T.unpack tn ++ ".") . M.lookup vn
      =<< variants tn
  vrs <- zipWithM put vts vs
  mkSum tn vn vrs
-- The value already resides on the server.
put _ (I.ValueLazyFFI _ r []) = pure r
put tn v@(I.ValueLazyFFI {}) = do
  -- A partially indexed array cannot be constructed on the server, as the
  -- 'index' command only indexes all the way down to an element, so this
  -- one does have to go through the interpreter.
  iv <- getLazy v
  put tn iv
put _ I.ValueAD {} = throwError "AD is not supported in FFI calls."
put _ v = error $ "Values of type " ++ show v ++ " are unsupported in FFI."

-- | The server sets the sizes of absent constructors to 0, so reject sums that
-- would lose one
losesSize :: ServerM a
losesSize =
  throwError $
    "A sum cannot be passed to a compiled entry point if a constructor that is absent from it "
      ++ "has a nonempty array, as the size of the array would be lost."

-- | The shape of the innermost elements of an array
elemOf :: I.ValueShape -> I.ValueShape
elemOf (I.ShapeDim _ shp) = elemOf shp
elemOf shp = shp

-- | The shape of the array an unzipped field from an array of records
fieldShape :: Name -> I.ValueShape -> I.ValueShape
fieldShape f (I.ShapeDim n shp) = I.ShapeDim n $ fieldShape f shp
fieldShape f (I.ShapeRecord fs)
  | Just shp <- M.lookup f fs = shp
fieldShape f shp = error $ "No field " ++ nameToString f ++ " in shape " ++ show shp ++ "."

projectField :: Name -> I.Value m -> I.Value m
projectField f (I.ValueArray shp a) = I.ValueArray (fieldShape f shp) $ fmap (projectField f) a
projectField f (I.ValueRecord fs)
  | Just v <- M.lookup f fs = v
projectField f v = error $ "No field " ++ nameToString f ++ " in value " ++ show v ++ "."

zipFields :: I.ValueShape -> [(Name, I.Value m)] -> I.Value m
zipFields shp@(I.ShapeDim n eshp) fvs =
  I.ValueArray shp $ toArray [zipFields eshp $ map (fmap (at i)) fvs | i <- [0 .. n - 1]]
  where
    at i (I.ValueArray _ a) = a A.! fromIntegral i
    at _ v = error $ "Expected an array of a field, but found: " ++ show v
zipFields _ fvs = I.ValueRecord $ M.fromList fvs

-- | How much of the shape of a value its type determines. Array dimensions may
-- be unknown at the type level, so they must be extracted from the actual
-- server-side value.
data ResShape
  = -- | An array of any rank; the argument describes its elements (after
    -- stripping array dimensions).
    ResArray ResShape
  | -- | A record, whose fields are described individually.
    ResRecord (M.Map Name ResShape)
  | -- | A sum type, whose constructor payloads are described individually.
    -- Only the payload of the constructor that is actually present can be
    -- inspected, so the resulting shape describes only that constructor.
    ResSum (M.Map Name [ResShape])
  | -- | Determined by the type alone.
    ResKnown I.ValueShape

-- | Determine the shape of a value residing on the server, consulting the
-- server for whatever the type did not settle.
resultShape :: ResShape -> ValueRef -> ServerM I.ValueShape
resultShape (ResKnown shp) _ = pure shp
resultShape (ResRecord fs) vr =
  I.ShapeRecord <$> M.traverseWithKey (\f shp -> resultShape shp =<< project vr f) fs
resultShape (ResSum cs) vr = do
  (c, vrs) <- destruct vr
  payload <- throwNothing ("Unexpected variant " ++ nameToString c ++ ".") $ M.lookup c cs
  I.ShapeSum . M.singleton c <$> zipWithM resultShape payload vrs
resultShape (ResArray eshp) vr = do
  dims <- shape vr
  foldr I.ShapeDim <$> elemShape (length dims) eshp vr <*> pure dims

-- | The shape of the elements of an array. The elements cannot be inspected
-- one at a time, as there may not be any, so a record is instead unzipped
-- into one array per field - which has a shape even when it is empty. The
-- outer dimensions of those arrays are the ones we started with, and are
-- dropped again.
elemShape :: Int -> ResShape -> ValueRef -> ServerM I.ValueShape
elemShape _ (ResKnown shp) _ = pure shp
elemShape k (ResRecord fs) arr
  | Just shps <- traverse knownShape fs = pure $ I.ShapeRecord shps
  | otherwise = do
      etn <- elemType =<< vtype arr
      order <- fieldOrder etn
      refs <- unzipArray arr $ length order
      I.ShapeRecord . M.fromList <$> zipWithM onField order refs
  where
    onField (f, _) ref = do
      shp <- maybe (unknownField f) (\e -> resultShape (arrayOf e) ref) $ M.lookup f fs
      pure (f, dropDims k shp)
    unknownField f =
      throwError $ "Unzipping produced unexpected field " ++ nameToString f ++ "."
elemShape _ (ResSum _) _ =
  -- Unlike records, an array of sums cannot be split into arrays that have a
  -- shape even when empty.
  throwError "Cannot determine the sizes of an array of sum types."
elemShape _ (ResArray _) _ =
  -- 'ResArray' covers every dimension at once, so it never describes the
  -- elements of an array.
  throwError "Array element is itself an array."

-- | The shape described, if the type determined all of it.
knownShape :: ResShape -> Maybe I.ValueShape
knownShape (ResKnown shp) = Just shp
knownShape (ResRecord fs) = I.ShapeRecord <$> traverse knownShape fs
knownShape _ = Nothing

-- | The shape of an array whose elements are described by the argument.
arrayOf :: ResShape -> ResShape
arrayOf (ResArray eshp) = ResArray eshp
arrayOf shp = ResArray shp

dropDims :: Int -> I.ValueShape -> I.ValueShape
dropDims 0 shp = shp
dropDims k (I.ShapeDim _ shp) = dropDims (k - 1) shp
dropDims _ _ = error "Unzipped field has too few dimensions."
