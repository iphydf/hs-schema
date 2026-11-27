{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DefaultSignatures   #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE InstanceSigs        #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE LambdaCase          #-}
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
    , genericCodecWith
    , invmap
    , refine
    , SumOptions (..)
    , Lenience (..)
    , defaultSumOptions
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
    , kept
    , keptWith
    , Unrecognised (..)
    , Skipping
    , skipping
    , unSkipping
      -- * Decoder
    , Config (..)
    , defaultConfig
    , DecodeError (..)
    ) where

import           Control.Applicative   ((<|>))
import           Control.Monad         (replicateM, replicateM_, when)
import qualified Data.Binary.Get       as B
import           Data.Binary.Put       (Put, putByteString, putLazyByteString,
                                        runPut)
import qualified Data.ByteString       as BS
import qualified Data.ByteString.Lazy  as BL
import           Data.Fix              (Fix (..))
import qualified Data.HashMap.Strict   as HashMap
import           Data.Int              (Int16, Int32, Int64, Int8)
import           Data.Maybe            (catMaybes, fromMaybe, isJust)
import qualified Data.MessagePack      as MP
import           Data.Proxy            (Proxy (..))
import           Data.Schema.Codec.Get
import           Data.Schema.Type      (Schema, SchemaF (..), Type (..),
                                        UnknownRule (..))
import           Data.Text             (Text)
import qualified Data.Text             as Text
import qualified Data.Text.Encoding    as Text
import           Data.Word             (Word16, Word32, Word64, Word8)
import           GHC.Generics
import           GHC.TypeNats          (KnownNat, Nat, natVal)

-- | The MessagePack writer, reader and schema of a type.
data Codec a = Codec
    { codecSchema  :: Schema
    , codecPut     :: a -> Put
    , codecGet     :: Get a
    , codecDefault :: Maybe a
      -- ^ The value of a field that is missing at the end of a record.
    , codecKnows   :: Maybe (Word64 -> Bool)
      -- ^ For a sum, the check for known tags.
    }

-- | The codec of a type written as @b@ is.
invmap :: (b -> a) -> (a -> b) -> Codec b -> Codec a
invmap to' from' c = c
    { codecPut = codecPut c . from'
    , codecGet = to' <$> codecGet c
    , codecDefault = to' <$> codecDefault c
    }

-- | Reject values that @check@ doesn't take, as malformed for this reason.
refine :: String -> (b -> Maybe a) -> (a -> b) -> Codec b -> Codec a
refine reason check from' c = c
    { codecPut = codecPut c . from'
    , codecGet = codecGet c >>= maybe (malformed reason) pure . check
    , codecDefault = codecDefault c >>= check
    }

plain :: Schema -> (a -> Put) -> Get a -> Codec a
plain s p g = Codec s p g Nothing Nothing

class HasCodec a where
    codec :: Codec a
    default codec :: (Generic a, GCodec (Rep a)) => Codec a
    codec = genericCodec

encode :: HasCodec a => a -> BS.ByteString
encode = BL.toStrict . runPut . codecPut codec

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
    codec = plain (atom TyBool) MP.putBool getBool
instance HasDefault Bool where
    defaultValue = False

word :: forall a. (Integral a, Bounded a) => Type -> Codec a
word ty = plain (atom ty) (MP.putWord . fromIntegral) $ getUint >>= \n ->
    if n <= fromIntegral (maxBound :: a)
        then pure (fromIntegral n)
        else malformed "integer out of range"

int :: forall a. (Integral a, Bounded a) => Type -> Codec a
int ty = plain (atom ty) (MP.putInt . fromIntegral) $ getInt >>= \n ->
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
        put (FixedBytes bs) = MP.putBinHeader size <> putByteString bs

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
    codec = plain (atom (TyMaxBin size)) (putBin . unMaxBytes) $ do
        len <- getBinHeader
        when (len > size) $ malformed "byte string too long"
        MaxBytes <$> getBytes len
      where
        size = natInt (Proxy @n)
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
    codec = plain (atom (TyMaxText size)) (putText . unMaxText) $ do
        len <- getStrHeader
        when (len > size) $ malformed "text too long"
        MaxText <$> getText len
      where
        size = natInt (Proxy @n)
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
    codec = plain (Fix (ListMax size (codecSchema inner))) (putList inner . unMaxList) $ do
        len <- getArrayHeader
        when (len > size) $ malformed "list too long"
        MaxList <$> replicateM len (codecGet inner)
      where
        size = natInt (Proxy @n)
        inner = codec :: Codec a
instance HasDefault (MaxList n a) where
    defaultValue = MaxList []

-- | Byte strings, text and lists of any length. They're for messages with a
-- limit on their total size.
instance HasCodec BS.ByteString where
    codec = plain (atom TyBin) putBin (getBinHeader >>= getBytes)
instance HasDefault BS.ByteString where
    defaultValue = BS.empty

instance HasCodec Text where
    codec = plain (atom TyText) putText (getStrHeader >>= getText)
instance HasDefault Text where
    defaultValue = Text.empty

instance HasCodec a => HasCodec [a] where
    codec = plain (Fix (List (codecSchema inner))) (putList inner) $
        getArrayHeader >>= (`replicateM` codecGet inner)
      where
        inner = codec :: Codec a
instance HasDefault [a] where
    defaultValue = []

-- | A pair is an array of its two values.
instance (HasCodec a, HasCodec b) => HasCodec (a, b) where
    codec = plain (Fix (Prod [codecSchema first, codecSchema second])) put $ do
        len <- getArrayHeader
        runFields len ((,) <$> field first <*> field second)
      where
        first = codec :: Codec a
        second = codec :: Codec b
        put (a, b) = MP.putArrayHeader 2 <> codecPut first a <> codecPut second b

putBin :: BS.ByteString -> Put
putBin bs = MP.putBinHeader (BS.length bs) <> putByteString bs

putText :: Text -> Put
putText t = let bs = Text.encodeUtf8 t in MP.putStrHeader (BS.length bs) <> putByteString bs

-- | Read text of this many bytes.
getText :: Int -> Get Text
getText len =
    either (const $ malformed "text not valid UTF-8") pure . Text.decodeUtf8' =<< getBytes len

putList :: Codec a -> [a] -> Put
putList c xs = MP.putArrayHeader (length xs) <> foldMap (codecPut c) xs

-- | Encode 'Maybe' as an empty or singleton list. It decodes as a list.
instance HasCodec a => HasCodec (Maybe a) where
    codec = plain (Fix (Optional (codecSchema inner))) put get
      where
        inner = codec :: Codec a
        put Nothing  = MP.putArrayHeader 0
        put (Just x) = MP.putArrayHeader 1 <> codecPut inner x
        get = getArrayHeader >>= \case
            0 -> pure Nothing
            1 -> Just <$> codecGet inner
            _ -> malformed "a Maybe of more than one value"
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
        , codecKnows = Nothing
        }
      where
        inner = codec :: Codec a

-- | An obsolete field. This encodes as @nil@ and accepts any value when
-- decoding.
data Retired = Retired
    deriving (Eq, Ord, Show)

instance HasCodec Retired where
    codec = Codec (Fix RetiredField) (const MP.putNil) (Retired <$ skipValue) (Just Retired) Nothing

-- | A value with the bytes it came as. They're written back unchanged, so
-- fields from a newer version stay. Equal by value.
data Kept a = Kept
    { keptValue :: a
    , keptBytes :: Maybe BS.ByteString
    }
    deriving (Show)

instance Eq a => Eq (Kept a) where
    a == b = keptValue a == keptValue b

-- | Keep a new value. It has no bytes yet.
kept :: a -> Kept a
kept x = Kept x Nothing

instance HasCodec a => HasCodec (Kept a) where
    codec = plain (codecSchema inner) put get
      where
        inner = codec :: Codec a
        put (Kept x bytes) = maybe (codecPut inner x) putByteString bytes
        get = do
            bytes <- captureValue
            x <- decodeBytes (codecGet inner) bytes >>= either rethrow pure
            pure (Kept x (Just bytes))

-- | Replace the value. Old fields the new value doesn't know stay after its
-- fields. In a sum, this happens inside a payload with the same tag.
keptWith :: forall a. HasCodec a => a -> Kept a -> Kept a
keptWith x old = Kept x (Just (maybe new (carried new) (keptBytes old)))
  where
    inner = codec :: Codec a
    new = BL.toStrict (runPut (codecPut inner x))
    carried
        | isJust (codecKnows inner) = carryPayload
        | otherwise                 = carryFields

-- | Run a reader on bytes, if they're what it expects.
readBytes :: B.Get b -> BS.ByteString -> Maybe b
readBytes g bs = case B.runGetOrFail g (BL.fromStrict bs) of
    Right (rest, _, x) | BL.null rest -> Just x
    _                                 -> Nothing

-- | Add the old record's extra fields to the new encoding. The old record is
-- from a version that knows more fields.
carryFields :: BS.ByteString -> BS.ByteString -> BS.ByteString
carryFields new old = fromMaybe new $ do
    (has, fields) <- readBytes ((,) <$> MP.getArrayHeader <*> B.getRemainingLazyByteString) new
    (had, extra) <- readBytes (MP.getArrayHeader >>= \n ->
        (,) n <$> (replicateM_ (min n has) MP.skipObject >> B.getRemainingLazyByteString)) old
    when (had <= has) Nothing
    pure $ BL.toStrict $ runPut $ MP.putArrayHeader had >> putLazyByteString fields >> putLazyByteString extra

-- | 'carryFields' on the payloads of two sum values with the same tag.
carryPayload :: BS.ByteString -> BS.ByteString -> BS.ByteString
carryPayload new old = fromMaybe new $ do
    (tag, payload) <- readBytes withPayload new
    (oldTag, oldPayload) <- readBytes withPayload old
    when (tag /= oldTag) Nothing
    pure $ BL.toStrict $ runPut $
        MP.putArrayHeader 2 >> MP.putWord tag >> putByteString (carryFields payload oldPayload)
  where
    withPayload = do
        n <- MP.getArrayHeader
        when (n /= 2) $ fail "not [tag, payload]"
        (,) <$> MP.getWord <*> (BL.toStrict <$> B.getRemainingLazyByteString)

-- | A sum value with an unknown tag. It holds the tag and the bytes of the
-- payload, if there is one. In a derived sum, a constructor with only an
-- 'Unrecognised' field takes all unknown values. They're written back
-- unchanged.
data Unrecognised = Unrecognised Word64 (Maybe BS.ByteString)
    deriving (Eq, Ord, Show)

-- | Read an unknown value after the tag.
getUnrecognised :: Word64 -> Bool -> Get Unrecognised
getUnrecognised tag payload =
    Unrecognised tag <$> if payload then Just <$> captureValue else pure Nothing

putUnrecognised :: Unrecognised -> Put
putUnrecognised (Unrecognised tag Nothing) = MP.putWord tag
putUnrecognised (Unrecognised tag (Just bs)) =
    MP.putArrayHeader 2 <> MP.putWord tag <> putByteString bs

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
        put (Skipping xs) = putList inner xs

-- | Check whether the sum knows the tag of the next value. Nothing is consumed.
knownTag :: Codec a -> Get Bool
knownTag c = case codecKnows c of
    Nothing    -> pure True
    Just knows -> lookAhead $ knows . fst <$> getSumHeader

-- | Get the tag of a sum value, and whether a payload follows.
getSumHeader :: Get (Word64, Bool)
getSumHeader = peekHeader >>= \case
    MP.HeaderArray _ -> do
        len <- getArrayHeader
        when (len /= 2) $ malformed "a sum's value with fields is [tag, payload]"
        (\tag -> (tag, True)) <$> getUint
    _ -> (\tag -> (tag, False)) <$> getUint

------------------------------------------------------------------------------
-- Checking schemas

-- | Find problems in a schema that the Haskell types can't rule out.
validate :: Schema -> [String]
validate (Fix s) = here s ++ foldMap validate s
  where
    here (Prod fields)
        | plainAfterAdded False fields =
            ["a field added later must come after the others"]
    here (Sum _ cons)
        | any (isJust . tagOf) cons && not (tagsMatch cons) =
            ["a sum with tags needs one per constructor, in increasing order"]
    here _ = []

    tagOf (Fix (Tag tag _)) = Just tag
    tagOf _                 = Nothing

    tagsMatch cons = case traverse tagOf cons of
        Just tags -> and (zipWith (<) tags (drop 1 tags)) && all isCon cons
        Nothing   -> False

    isCon (Fix (Tag _ (Fix Con{}))) = True
    isCon _                         = False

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

-- | Decode record fields while tracking remaining array elements. Missing
-- trailing fields use default values. 'runFields' skips extra elements.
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

-- | Options for deriving the codec of a sum.
data SumOptions = SumOptions
    { sumTags     :: Maybe [Word64]
      -- ^ The tags of the constructors on the wire, in order. By default, they
      -- count from 0. A catch-all constructor has none.
    , sumLenience :: Lenience
    }

-- | The values of known tags that go to the catch-all constructor.
data Lenience
    = Strict
      -- ^ None.
    | UnknownTags
      -- ^ Those with an unknown tag inside. Malformed ones are errors.
    | AnyError
      -- ^ All that don't decode.
    deriving (Eq, Show)

defaultSumOptions :: SumOptions
defaultSumOptions = SumOptions { sumTags = Nothing, sumLenience = Strict }

genericCodec :: (Generic a, GCodec (Rep a)) => Codec a
genericCodec = genericCodecWith defaultSumOptions

genericCodecWith :: forall a. (Generic a, GCodec (Rep a)) => SumOptions -> Codec a
genericCodecWith opts = Codec
    { codecSchema = codecSchema g
    , codecPut = codecPut g . from
    , codecGet = to <$> codecGet g
    , codecDefault = Nothing
    , codecKnows = codecKnows g
    }
  where
    g = gcodec opts :: Codec (Rep a ())

class GCodec f where
    gcodec :: SumOptions -> Codec (f p)

-- | Single-constructor type codec. A newtype encodes as the inner field. A
-- record encodes as a field array.
instance (Datatype d, Constructor c, GFields f) => GCodec (D1 d (C1 c f)) where
    gcodec :: forall p. SumOptions -> Codec (D1 d (C1 c f) p)
    gcodec _
        | isNewtype dt = plain
            (Fix (Newtype name (Fix (Prod (gfieldsSchemas (Proxy @f))))))
            (\(M1 (M1 x)) -> gfieldsPut x)
            (M1 . M1 <$> runFields 1 gfieldsGet)
        | otherwise = plain
            (Fix (Sum name [Fix (Con (conName con) (Fix (Prod (gfieldsSchemas (Proxy @f)))))]))
            (\(M1 (M1 x)) -> MP.putArrayHeader arity <> gfieldsPut x)
            (getArrayHeader >>= \n -> M1 . M1 <$> runFields n gfieldsGet)
      where
        dt = undefined :: D1 d (C1 c f) p
        con = undefined :: C1 c f p
        name = Just (moduleName dt, datatypeName dt)
        arity = gfieldsCount (Proxy @f)

-- | A type with several constructors.
instance (Datatype d, GCons a, GCons b) => GCodec (D1 d (a :+: b)) where
    gcodec :: forall p. SumOptions -> Codec (D1 d (a :+: b) p)
    gcodec opts = Codec
        { codecSchema = keep $ Fix $ Sum (Just (moduleName dt, datatypeName dt)) $
            case sumTags opts of
                Nothing    -> cons
                Just given -> tagged given cons
        , codecPut = \(M1 x) -> gconsPut tagOf 0 x
        , codecGet = do
            (tag, payload) <- getSumHeader
            case (HashMap.lookup tag indexOf >>= gconsGet p, catchAll) of
                (Just k, Just other) | sumLenience opts /= Strict -> do
                    u@(Unrecognised _ bytes) <- getUnrecognised tag payload
                    decodeBytes (k payload) (fromMaybe BS.empty bytes) >>= \case
                        Right x -> pure (M1 x)
                        Left err
                            | lenient err -> pure (M1 (other u))
                            | otherwise   -> rethrow err
                (Just k, _)        -> M1 <$> k payload
                (Nothing, Just other) -> M1 . other <$> getUnrecognised tag payload
                (Nothing, Nothing) -> unknownTag tag
        , codecDefault = Nothing
        , codecKnows = Just $ \tag -> isJust catchAll || HashMap.member tag indexOf
        }
      where
        p = Proxy @(a :+: b)
        dt = undefined :: D1 d (a :+: b) p
        cons = gconsSchemas p
        count = gconsCount p
        catchAll = gconsCatchAll p
        keep = if isJust catchAll then Fix . OnUnknown Keep else id
        tags = fromMaybe [0 ..] (sumTags opts)
        tagOf i = case drop i tags of
            tag : _ -> tag
            []      -> fromIntegral i
        indexOf = HashMap.fromList (zip (take count tags) [0 ..])
        lenient err = case (sumLenience opts, err) of
            (AnyError, _)               -> True
            (UnknownTags, UnknownTag _) -> True
            _                           -> False

-- | Tag the constructors in order. 'validate' reports any mismatch.
tagged :: [Word64] -> [Schema] -> [Schema]
tagged (tag : tags) (con : cons) = Fix (Tag tag con) : tagged tags cons
tagged tags cons                 = map (\tag -> Fix (Tag tag (Fix Empty))) tags ++ cons

class GCons f where
    -- | The number of constructors with a tag.
    gconsCount :: Proxy f -> Int
    gconsSchemas :: Proxy f -> [Schema]
    -- | Write the constructor at this index, given the tag of each index.
    gconsPut :: (Int -> Word64) -> Int -> f p -> Put
    -- | Read the constructor at this index.
    gconsGet :: Proxy f -> Int -> Maybe (Bool -> Get (f p))
    gconsCatchAll :: Proxy f -> Maybe (Unrecognised -> f p)

instance (GCons a, GCons b) => GCons (a :+: b) where
    gconsCount _ = gconsCount (Proxy @a) + gconsCount (Proxy @b)
    gconsSchemas _ = gconsSchemas (Proxy @a) ++ gconsSchemas (Proxy @b)
    gconsPut tagOf i (L1 x) = gconsPut tagOf i x
    gconsPut tagOf i (R1 x) = gconsPut tagOf (i + gconsCount (Proxy @a)) x
    gconsGet _ i
        | i < left  = (\k -> fmap L1 . k) <$> gconsGet (Proxy @a) i
        | otherwise = (\k -> fmap R1 . k) <$> gconsGet (Proxy @b) (i - left)
      where
        left = gconsCount (Proxy @a)
    gconsCatchAll _ =
        (fmap L1 <$> gconsCatchAll (Proxy @a)) <|> (fmap R1 <$> gconsCatchAll (Proxy @b))

-- | A constructor without fields is its bare tag, one with a field is
-- @[tag, field]@, and one with several is @[tag, [field, ...]]@.
instance {-# OVERLAPPABLE #-} (Constructor c, GFields f) => GCons (C1 c f) where
    gconsCount _ = 1
    gconsSchemas _ =
        [Fix (Con (conName (undefined :: C1 c f ())) (Fix (Prod (gfieldsSchemas (Proxy @f)))))]
    gconsPut tagOf i (M1 x) = case arity of
        0 -> MP.putWord tag
        1 -> MP.putArrayHeader 2 <> MP.putWord tag <> gfieldsPut x
        _ -> MP.putArrayHeader 2 <> MP.putWord tag <> MP.putArrayHeader arity <> gfieldsPut x
      where
        tag = tagOf i
        arity = gfieldsCount (Proxy @f)
    gconsGet _ 0 = Just $ \payload -> M1 <$> case (arity, payload) of
        (0, False) -> runFields 0 gfieldsGet
        (1, True) -> runFields 1 gfieldsGet
        (_, True) | arity > 1 -> getArrayHeader >>= \n -> runFields n gfieldsGet
        _ -> malformed "constructor doesn't match its payload"
      where
        arity = gfieldsCount (Proxy @f)
    gconsGet _ _ = Nothing
    gconsCatchAll _ = Nothing

-- | The catch-all constructor. It has no tag and takes all values with unknown
-- tags.
instance {-# OVERLAPPING #-} GCons (C1 c (S1 s (K1 i Unrecognised))) where
    gconsCount _ = 0
    gconsSchemas _ = []
    gconsPut _ _ (M1 (M1 (K1 u))) = putUnrecognised u
    gconsGet _ _ = Nothing
    gconsCatchAll _ = Just (M1 . M1 . K1)

class GFields f where
    gfieldsCount :: Proxy f -> Int
    gfieldsSchemas :: Proxy f -> [Schema]
    gfieldsPut :: f p -> Put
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
