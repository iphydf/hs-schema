{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DefaultSignatures   #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE InstanceSigs        #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData          #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}
-- | MessagePack encoders, decoders and schemas, derived together from Haskell
-- types. The encoding is described in @doc/msgpack.md@.
module Data.Schema.Codec
    ( Codec (..)
    , HasCodec (..)
    , HasDefault (..)
    , encode
    , decode
    , decodeWith
    , schemaOf
    , validate
      -- * Wrapper types
    , FixedBytes
    , fixedBytes
    , unFixedBytes
    , MaxBytes
    , maxBytes
    , unMaxBytes
    , MaxText
    , maxText
    , unMaxText
    , MaxList
    , maxList
    , unMaxList
    , Since (..)
    , Retired (..)
    , Kept (..)
    , Skipping
    , skipping
    , unSkipping
      -- * Reading
    , Config (..)
    , defaultConfig
    , DecodeError (..)
    ) where

import           Control.Monad           (replicateM, replicateM_, when)
import qualified Data.ByteString         as BS
import           Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import qualified Data.ByteString.Lazy    as BL
import           Data.Fix                (Fix (..))
import           Data.Int                (Int16, Int32, Int64, Int8)
import           Data.Maybe              (catMaybes)
import           Data.Proxy              (Proxy (..))
import           Data.Schema.Codec.Get
import           Data.Schema.Codec.Put
import           Data.Schema.Type        (Schema, SchemaF (..), Type (..),
                                          UnknownRule (..))
import           Data.Text               (Text)
import qualified Data.Text               as Text
import qualified Data.Text.Encoding      as Text
import           Data.Word               (Word16, Word32, Word64, Word8)
import           GHC.Generics
import           GHC.TypeNats            (KnownNat, Nat, natVal)

-- | The MessagePack writer, reader and schema of a type.
data Codec a = Codec
    { codecSchema  :: Schema
    , codecPut     :: a -> Builder
    , codecGet     :: Get a
    , codecDefault :: Maybe a
      -- ^ The value of a field that is missing at the end of a record.
    , codecTags    :: Maybe Word64
      -- ^ The number of constructors of a sum.
    }

plain :: Schema -> (a -> Builder) -> Get a -> Codec a
plain s p g = Codec s p g Nothing Nothing

class HasCodec a where
    codec :: Codec a
    default codec :: (Generic a, GCodec (Rep a)) => Codec a
    codec = genericCodec

encode :: HasCodec a => a -> BS.ByteString
encode = BL.toStrict . toLazyByteString . codecPut codec

decode :: HasCodec a => BS.ByteString -> Either DecodeError a
decode = decodeWith defaultConfig

decodeWith :: HasCodec a => Config -> BS.ByteString -> Either DecodeError a
decodeWith c = runGet c (codecGet codec)

schemaOf :: forall a proxy. HasCodec a => proxy a -> Schema
schemaOf _ = codecSchema (codec :: Codec a)

-- | The value a field added later takes when it's missing.
class HasDefault a where
    defaultValue :: a

atom :: Type -> Schema
atom = Fix . Atom

natInt :: KnownNat n => Proxy n -> Int
natInt = fromIntegral . natVal

------------------------------------------------------------------------------
-- Values

instance HasCodec Bool where
    codec = plain (atom TyBool) putBool getBool
instance HasDefault Bool where
    defaultValue = False

word :: forall a. (Integral a, Bounded a) => Type -> Codec a
word ty = plain (atom ty) (putUint . fromIntegral) $ getUint >>= \n ->
    if n <= fromIntegral (maxBound :: a)
        then pure (fromIntegral n)
        else malformed "integer out of range"

int :: forall a. (Integral a, Bounded a) => Type -> Codec a
int ty = plain (atom ty) (putInt . fromIntegral) $ getInt >>= \n ->
    if n >= fromIntegral (minBound :: a) && n <= fromIntegral (maxBound :: a)
        then pure (fromIntegral n)
        else malformed "integer out of range"

instance HasCodec Word8 where codec = word TyWord8
instance HasCodec Word16 where codec = word TyWord16
instance HasCodec Word32 where codec = word TyWord32
instance HasCodec Word64 where codec = word TyWord64
instance HasCodec Int8 where codec = int TyInt8
instance HasCodec Int16 where codec = int TyInt16
instance HasCodec Int32 where codec = int TyInt32
instance HasCodec Int64 where codec = int TyInt64
instance HasDefault Word8 where defaultValue = 0
instance HasDefault Word16 where defaultValue = 0
instance HasDefault Word32 where defaultValue = 0
instance HasDefault Word64 where defaultValue = 0
instance HasDefault Int8 where defaultValue = 0
instance HasDefault Int16 where defaultValue = 0
instance HasDefault Int32 where defaultValue = 0
instance HasDefault Int64 where defaultValue = 0

-- | Exactly @n@ bytes.
newtype FixedBytes (n :: Nat) = FixedBytes BS.ByteString
    deriving (Eq, Ord, Show)

fixedBytes :: forall n. KnownNat n => BS.ByteString -> Maybe (FixedBytes n)
fixedBytes bs
    | BS.length bs == natInt (Proxy @n) = Just (FixedBytes bs)
    | otherwise = Nothing

unFixedBytes :: FixedBytes n -> BS.ByteString
unFixedBytes (FixedBytes bs) = bs

instance KnownNat n => HasCodec (FixedBytes n) where
    codec = plain (atom (TyFixedBin size)) put $ do
        len <- getBinHeader
        when (len /= size) $ malformed "byte string of the wrong size"
        FixedBytes <$> getBytes len
      where
        size = natInt (Proxy @n)
        put (FixedBytes bs) = putBinHeader size <> byteString bs

-- | At most @n@ bytes.
newtype MaxBytes (n :: Nat) = MaxBytes BS.ByteString
    deriving (Eq, Ord, Show)

maxBytes :: forall n. KnownNat n => BS.ByteString -> Maybe (MaxBytes n)
maxBytes bs
    | BS.length bs <= natInt (Proxy @n) = Just (MaxBytes bs)
    | otherwise = Nothing

unMaxBytes :: MaxBytes n -> BS.ByteString
unMaxBytes (MaxBytes bs) = bs

instance KnownNat n => HasCodec (MaxBytes n) where
    codec = plain (atom (TyMaxBin size)) put $ do
        len <- getBinHeader
        when (len > size) $ malformed "byte string too long"
        MaxBytes <$> getBytes len
      where
        size = natInt (Proxy @n)
        put (MaxBytes bs) = putBinHeader (BS.length bs) <> byteString bs
instance HasDefault (MaxBytes n) where
    defaultValue = MaxBytes BS.empty

-- | Text of at most @n@ bytes of UTF-8.
newtype MaxText (n :: Nat) = MaxText Text
    deriving (Eq, Ord, Show)

maxText :: forall n. KnownNat n => Text -> Maybe (MaxText n)
maxText t
    | BS.length (Text.encodeUtf8 t) <= natInt (Proxy @n) = Just (MaxText t)
    | otherwise = Nothing

unMaxText :: MaxText n -> Text
unMaxText (MaxText t) = t

instance KnownNat n => HasCodec (MaxText n) where
    codec = plain (atom (TyMaxText size)) put $ do
        len <- getStrHeader
        when (len > size) $ malformed "text too long"
        either (const $ malformed "text not valid UTF-8") (pure . MaxText)
            . Text.decodeUtf8' =<< getBytes len
      where
        size = natInt (Proxy @n)
        put (MaxText t) =
            let bs = Text.encodeUtf8 t in putStrHeader (BS.length bs) <> byteString bs
instance HasDefault (MaxText n) where
    defaultValue = MaxText Text.empty

-- | At most @n@ elements.
newtype MaxList (n :: Nat) a = MaxList [a]
    deriving (Eq, Ord, Show)

maxList :: forall n a. KnownNat n => [a] -> Maybe (MaxList n a)
maxList xs
    | length xs <= natInt (Proxy @n) = Just (MaxList xs)
    | otherwise = Nothing

unMaxList :: MaxList n a -> [a]
unMaxList (MaxList xs) = xs

instance (KnownNat n, HasCodec a) => HasCodec (MaxList n a) where
    codec = plain (Fix (ListMax size (codecSchema inner))) put $ do
        len <- getArrayHeader
        when (len > size) $ malformed "list too long"
        MaxList <$> replicateM len (codecGet inner)
      where
        size = natInt (Proxy @n)
        inner = codec :: Codec a
        put (MaxList xs) = putArrayHeader (length xs) <> foldMap (codecPut inner) xs
instance HasDefault (MaxList n a) where
    defaultValue = MaxList []

-- | @nil@, or the value.
instance HasCodec a => HasCodec (Maybe a) where
    codec = plain (Fix (Optional (codecSchema inner))) put get
      where
        inner = codec :: Codec a
        put Nothing  = putNil
        put (Just x) = codecPut inner x
        get = peekByte >>= \b ->
            if b == 0xc0 then Nothing <$ getNil else Just <$> codecGet inner
instance HasDefault (Maybe a) where
    defaultValue = Nothing

------------------------------------------------------------------------------
-- Changing formats

-- | A field added in version @v@. If it's missing, the reader uses the default.
newtype Since (v :: Nat) a = Since { unSince :: a }
    deriving (Eq, Ord, Show)

instance (KnownNat v, HasCodec a, HasDefault a) => HasCodec (Since v a) where
    codec = Codec
        { codecSchema = Fix (AddedIn (natInt (Proxy @v)) (codecSchema inner))
        , codecPut = codecPut inner . unSince
        , codecGet = Since <$> codecGet inner
        , codecDefault = Just (Since defaultValue)
        , codecTags = Nothing
        }
      where
        inner = codec :: Codec a

-- | A field no longer used. It's written as @nil@, and anything is accepted
-- in its place.
data Retired = Retired
    deriving (Eq, Ord, Show)

instance HasCodec Retired where
    codec = Codec (Fix RetiredField) (const putNil) (Retired <$ skipValue) (Just Retired) Nothing

-- | A value of a sum. Values with unknown tags are kept as bytes and written
-- back unchanged.
data Kept a
    = Known a
    | Unknown BS.ByteString
    deriving (Eq, Ord, Show)

instance HasCodec a => HasCodec (Kept a) where
    codec = plain (Fix (OnUnknown Keep (codecSchema inner))) put get
      where
        inner = codec :: Codec a
        put (Known x)    = codecPut inner x
        put (Unknown bs) = byteString bs
        get = knownTag inner >>= \known ->
            if known then Known <$> codecGet inner else Unknown <$> captureValue

-- | At most @n@ values of a sum. Values with unknown tags are left out.
newtype Skipping (n :: Nat) a = Skipping [a]
    deriving (Eq, Ord, Show)

skipping :: forall n a. KnownNat n => [a] -> Maybe (Skipping n a)
skipping xs
    | length xs <= natInt (Proxy @n) = Just (Skipping xs)
    | otherwise = Nothing

unSkipping :: Skipping n a -> [a]
unSkipping (Skipping xs) = xs

instance (KnownNat n, HasCodec a) => HasCodec (Skipping n a) where
    codec = plain (Fix (ListMax size (Fix (OnUnknown Skip (codecSchema inner))))) put $ do
        len <- getArrayHeader
        when (len > size) $ malformed "list too long"
        Skipping . catMaybes <$> replicateM len (knownTag inner >>= \known ->
            if known then Just <$> codecGet inner else Nothing <$ skipValue)
      where
        size = natInt (Proxy @n)
        inner = codec :: Codec a
        put (Skipping xs) = putArrayHeader (length xs) <> foldMap (codecPut inner) xs

-- | Check whether the sum knows the tag of the next value. Nothing is consumed.
knownTag :: Codec a -> Get Bool
knownTag c = case codecTags c of
    Nothing    -> pure True
    Just count -> lookAhead $ (< count) . fst <$> getSumHeader

isArrayStart :: Word8 -> Bool
isArrayStart b = (b >= 0x90 && b < 0xa0) || b == 0xdc || b == 0xdd

-- | Get the tag of a sum value, and whether a payload follows.
getSumHeader :: Get (Word64, Bool)
getSumHeader = peekByte >>= \b ->
    if isArrayStart b
        then do
            len <- getArrayHeader
            when (len /= 2) $ malformed "a sum's value with fields is [tag, payload]"
            (\tag -> (tag, True)) <$> getUint
        else (\tag -> (tag, False)) <$> getUint

------------------------------------------------------------------------------
-- Checking schemas

-- | Find problems in a schema that the Haskell types can't rule out.
validate :: Schema -> [String]
validate (Fix s) = here s ++ foldMap validate s
  where
    here (Optional (Fix inner))
        | nilable inner = ["a Maybe of something that can be nil is ambiguous"]
    here (Prod fields)
        | plainAfterAdded False fields =
            ["a field added later must come after the others"]
    here _ = []

    nilable (Optional _)        = True
    nilable RetiredField        = True
    nilable (Field _ (Fix x))   = nilable x
    nilable (AddedIn _ (Fix x)) = nilable x
    nilable (Newtype _ (Fix x)) = nilable x
    nilable _                   = False

    plainAfterAdded _ [] = False
    plainAfterAdded seen (Fix f : rest)
        | added f = plainAfterAdded True rest
        | seen = True
        | otherwise = plainAfterAdded seen rest

    added (Field _ (Fix x)) = added x
    added AddedIn{}         = True
    added RetiredField      = True
    added _                 = False

------------------------------------------------------------------------------
-- Generic derivation

-- | A reader for record fields, counting down the array elements left. Fields
-- past the end of the array take their defaults, and 'runFields' skips the
-- elements left over.
newtype Fields a = Fields (Int -> Get (a, Int))

instance Functor Fields where
    fmap f (Fields g) = Fields $ fmap (\(x, n) -> (f x, n)) . g

instance Applicative Fields where
    pure x = Fields $ \n -> pure (x, n)
    Fields f <*> Fields x = Fields $ \n -> do
        (f', n') <- f n
        (x', n'') <- x n'
        pure (f' x', n'')

runFields :: Int -> Fields a -> Get a
runFields n (Fields f) = do
    (x, left) <- f n
    replicateM_ left skipValue
    pure x

field :: Codec a -> Fields a
field c = Fields $ \n ->
    if n > 0
        then (\x -> (x, n - 1)) <$> codecGet c
        else case codecDefault c of
            Just d  -> pure (d, 0)
            Nothing -> malformed "missing field"

genericCodec :: forall a. (Generic a, GCodec (Rep a)) => Codec a
genericCodec = Codec
    { codecSchema = codecSchema g
    , codecPut = codecPut g . from
    , codecGet = to <$> codecGet g
    , codecDefault = Nothing
    , codecTags = codecTags g
    }
  where
    g = gcodec :: Codec (Rep a ())

class GCodec f where
    gcodec :: Codec (f p)

-- | A type with one constructor. A newtype is written as its field, and a
-- record as an array of the fields.
instance (Datatype d, Constructor c, GFields f) => GCodec (D1 d (C1 c f)) where
    gcodec :: forall p. Codec (D1 d (C1 c f) p)
    gcodec
        | isNewtype dt = plain
            (Fix (Newtype name (Fix (Prod (gfieldsSchemas (Proxy @f))))))
            (\(M1 (M1 x)) -> gfieldsPut x)
            (M1 . M1 <$> runFields 1 gfieldsGet)
        | otherwise = plain
            (Fix (Sum name [Fix (Con (conName con) (Fix (Prod (gfieldsSchemas (Proxy @f)))))]))
            (\(M1 (M1 x)) -> putArrayHeader arity <> gfieldsPut x)
            (getArrayHeader >>= \n -> M1 . M1 <$> runFields n gfieldsGet)
      where
        dt = undefined :: D1 d (C1 c f) p
        con = undefined :: C1 c f p
        name = Just (moduleName dt, datatypeName dt)
        arity = gfieldsCount (Proxy @f)

-- | A type with several constructors.
instance (Datatype d, GCons a, GCons b) => GCodec (D1 d (a :+: b)) where
    gcodec :: forall p. Codec (D1 d (a :+: b) p)
    gcodec = Codec
        { codecSchema = Fix (Sum (Just (moduleName dt, datatypeName dt)) (gconsSchemas (Proxy @(a :+: b))))
        , codecPut = \(M1 x) -> gconsPut 0 x
        , codecGet = do
            (tag, payload) <- getSumHeader
            case gconsGet (Proxy @(a :+: b)) tag of
                Just k  -> M1 <$> k payload
                Nothing -> unknownTag tag
        , codecDefault = Nothing
        , codecTags = Just (fromIntegral (gconsCount (Proxy @(a :+: b))))
        }
      where
        dt = undefined :: D1 d (a :+: b) p

class GCons f where
    gconsCount :: Proxy f -> Int
    gconsSchemas :: Proxy f -> [Schema]
    gconsPut :: Word64 -> f p -> Builder
    gconsGet :: Proxy f -> Word64 -> Maybe (Bool -> Get (f p))

instance (GCons a, GCons b) => GCons (a :+: b) where
    gconsCount _ = gconsCount (Proxy @a) + gconsCount (Proxy @b)
    gconsSchemas _ = gconsSchemas (Proxy @a) ++ gconsSchemas (Proxy @b)
    gconsPut tag (L1 x) = gconsPut tag x
    gconsPut tag (R1 x) = gconsPut (tag + fromIntegral (gconsCount (Proxy @a))) x
    gconsGet _ tag
        | tag < left = (\k -> fmap L1 . k) <$> gconsGet (Proxy @a) tag
        | otherwise  = (\k -> fmap R1 . k) <$> gconsGet (Proxy @b) (tag - left)
      where
        left = fromIntegral (gconsCount (Proxy @a))

-- | A constructor without fields is its bare tag, one with a field is
-- @[tag, field]@, and one with several is @[tag, [field, ...]]@.
instance (Constructor c, GFields f) => GCons (C1 c f) where
    gconsCount _ = 1
    gconsSchemas _ =
        [Fix (Con (conName (undefined :: C1 c f ())) (Fix (Prod (gfieldsSchemas (Proxy @f)))))]
    gconsPut tag (M1 x) = case arity of
        0 -> putUint tag
        1 -> putArrayHeader 2 <> putUint tag <> gfieldsPut x
        _ -> putArrayHeader 2 <> putUint tag <> putArrayHeader arity <> gfieldsPut x
      where
        arity = gfieldsCount (Proxy @f)
    gconsGet _ 0 = Just $ \payload -> M1 <$> case (arity, payload) of
        (0, False) -> runFields 0 gfieldsGet
        (1, True) -> runFields 1 gfieldsGet
        (_, True) | arity > 1 -> getArrayHeader >>= \n -> runFields n gfieldsGet
        _ -> malformed "constructor doesn't match its payload"
      where
        arity = gfieldsCount (Proxy @f)
    gconsGet _ _ = Nothing

class GFields f where
    gfieldsCount :: Proxy f -> Int
    gfieldsSchemas :: Proxy f -> [Schema]
    gfieldsPut :: f p -> Builder
    gfieldsGet :: Fields (f p)

instance GFields U1 where
    gfieldsCount _ = 0
    gfieldsSchemas _ = []
    gfieldsPut U1 = mempty
    gfieldsGet = pure U1

instance (GFields a, GFields b) => GFields (a :*: b) where
    gfieldsCount _ = gfieldsCount (Proxy @a) + gfieldsCount (Proxy @b)
    gfieldsSchemas _ = gfieldsSchemas (Proxy @a) ++ gfieldsSchemas (Proxy @b)
    gfieldsPut (a :*: b) = gfieldsPut a <> gfieldsPut b
    gfieldsGet = (:*:) <$> gfieldsGet <*> gfieldsGet

instance (Selector s, HasCodec a) => GFields (S1 s (K1 i a)) where
    gfieldsCount _ = 1
    gfieldsSchemas _ = case selName (undefined :: S1 s (K1 i a) ()) of
        ""   -> [codecSchema inner]
        name -> [Fix (Field name (codecSchema inner))]
      where
        inner = codec :: Codec a
    gfieldsPut (M1 (K1 x)) = codecPut codec x
    gfieldsGet = M1 . K1 <$> field codec
