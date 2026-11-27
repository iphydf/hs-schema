{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData          #-}
{-# LANGUAGE TypeApplications    #-}
module Data.Schema.CodecSpec (spec) where

import qualified Data.ByteString      as BS
import qualified Data.ByteString.Lazy as BL
import           Data.Int             (Int16, Int64, Int8)
import           Data.Maybe           (fromJust)
import qualified Data.MessagePack     as MP
import           Data.Proxy           (Proxy (..))
import           Data.Schema.Codec
import qualified Data.Text            as Text
import           Data.Word            (Word32, Word64, Word8)
import           GHC.Generics         (Generic)
import           Test.Hspec
import           Test.QuickCheck

data One = One Word8
    deriving (Eq, Show, Generic)
instance HasCodec One

data Two = Two Word8 Word8
    deriving (Eq, Show, Generic)
instance HasCodec Two
instance Arbitrary Two where
    arbitrary = Two <$> arbitrary <*> arbitrary

newtype Id = Id Word32
    deriving (Eq, Show, Generic)
instance HasCodec Id

data Shape
    = Point
    | Circle Word8
    | Rect Word8 Word8
    deriving (Eq, Show, Generic)
instance HasCodec Shape
instance Arbitrary Shape where
    arbitrary = oneof [pure Point, Circle <$> arbitrary, Rect <$> arbitrary <*> arbitrary]

-- | 'Two' with a field added in version 2.
data TwoV2 = TwoV2 Word8 Word8 (Since 2 (Maybe Word8))
    deriving (Eq, Show, Generic)
instance HasCodec TwoV2

-- | 'TwoV2' with its second field retired.
data TwoV3 = TwoV3 Word8 Retired (Since 2 (Maybe Word8))
    deriving (Eq, Show, Generic)
instance HasCodec TwoV3

-- | 'Shape' with a constructor added.
data ShapeV2
    = PointV2
    | CircleV2 Word8
    | RectV2 Word8 Word8
    | TriangleV2 Word8 Word8 Word8
    deriving (Eq, Show, Generic)
instance HasCodec ShapeV2

-- | A plain field after one added later.
data Bad = Bad (Since 2 (Maybe Word8)) Word8
    deriving (Eq, Show, Generic)
instance HasCodec Bad

-- Same types for msgpack-types, so we can compare the bytes.
data TwoMP = TwoMP Word8 Word8
    deriving (Eq, Show, Generic)
instance MP.MessagePack TwoMP

data ShapeMP
    = PointMP
    | CircleMP Word8
    | RectMP Word8 Word8
    deriving (Eq, Show, Generic)
instance MP.MessagePack ShapeMP

toMP :: Shape -> ShapeMP
toMP Point      = PointMP
toMP (Circle r) = CircleMP r
toMP (Rect w h) = RectMP w h

packMP :: MP.MessagePack a => a -> BS.ByteString
packMP = BL.toStrict . MP.pack

bytes :: [Word8] -> BS.ByteString
bytes = BS.pack

strict :: Config
strict = defaultConfig { configShortestOnly = True }

roundTrips :: (HasCodec a, Eq a, Show a) => a -> Property
roundTrips x = decode (encode x) === Right x

spec :: Spec
spec = do
    describe "encode" $ do
        it "writes a record as an array, even with one field" $ do
            encode (One 7) `shouldBe` bytes [0x91, 7]
            encode (Two 7 8) `shouldBe` bytes [0x92, 7, 8]
        it "writes a newtype as its field" $
            encode (Id 7) `shouldBe` bytes [7]
        it "writes a constructor as its tag, [tag, field] or [tag, [fields]]" $ do
            encode Point `shouldBe` bytes [0]
            encode (Circle 7) `shouldBe` bytes [0x92, 1, 7]
            encode (Rect 7 8) `shouldBe` bytes [0x92, 2, 0x92, 7, 8]
        it "writes Nothing as nil and Just as the value" $ do
            encode (Nothing :: Maybe Word8) `shouldBe` bytes [0xc0]
            encode (Just (7 :: Word8)) `shouldBe` bytes [7]
        it "writes integers in their shortest form" $ do
            encode (-1 :: Int8) `shouldBe` bytes [0xff]
            encode (-33 :: Int8) `shouldBe` bytes [0xd0, 0xdf]
            encode (200 :: Int16) `shouldBe` bytes [0xcc, 200]
            encode (0x10000 :: Word32) `shouldBe` bytes [0xce, 0, 1, 0, 0]

    describe "the same bytes as msgpack-types" $ do
        it "for unsigned integers" $ property $ \(n :: Word64) ->
            encode n === packMP n
        it "for signed integers" $ property $ \(n :: Int64) ->
            encode n === packMP n
        it "for byte strings" $ property $ \ws ->
            let bs = BS.pack (take 1000 ws) in
            encode (fromJust (maxBytes @1000 bs)) === packMP bs
        it "for records with several fields" $ property $ \(Two a b) ->
            encode (Two a b) === packMP (TwoMP a b)
        it "for sums" $ property $ \shape ->
            encode (shape :: Shape) === packMP (toMP shape)

    describe "decode" $ do
        it "reads sums" $ property (roundTrips :: Shape -> Property)
        it "reads records" $ property (roundTrips :: Two -> Property)
        it "reads signed integers" $ property (roundTrips :: Int64 -> Property)
        it "reads Maybe" $ property (roundTrips :: Maybe Word8 -> Property)
        it "reads text" $ property $ \s ->
            roundTrips (fromJust (maxText @100 (Text.pack (take 25 s))))
        it "rejects bytes after the value" $
            decode @Two (bytes [0x92, 7, 8, 0]) `shouldSatisfy` isLeft
        it "rejects a byte string longer than its maximum" $
            decode @(MaxBytes 4) (bytes [0xc4, 5, 1, 2, 3, 4, 5]) `shouldSatisfy` isLeft
        it "rejects text that isn't UTF-8" $
            decode @(MaxText 4) (bytes [0xa1, 0xff]) `shouldSatisfy` isLeft
        it "rejects an array claiming more elements than it has bytes" $
            decode @(MaxList 4294967295 Word8) (bytes [0xdd, 0xff, 0xff, 0xff, 0xff])
                `shouldBe` Left (Malformed "array longer than its bytes")
        it "rejects a record missing a field" $
            decode @Two (bytes [0x91, 7]) `shouldSatisfy` isLeft

    describe "changing a format" $ do
        it "gives a field added later its default when it's missing" $
            decode (encode (Two 7 8)) `shouldBe` Right (TwoV2 7 8 (Since Nothing))
        it "skips fields after the ones a reader knows" $
            decode (encode (TwoV2 7 8 (Since (Just 9)))) `shouldBe` Right (Two 7 8)
        it "writes a retired field as nil and accepts anything in its place" $ do
            encode (TwoV3 7 Retired (Since Nothing)) `shouldBe` bytes [0x93, 7, 0xc0, 0xc0]
            decode (encode (TwoV2 7 8 (Since (Just 9))))
                `shouldBe` Right (TwoV3 7 Retired (Since (Just 9)))
        it "rejects a constructor it doesn't know" $
            decode @Shape (encode (TriangleV2 1 2 3)) `shouldBe` Left (UnknownTag 3)
        it "keeps a constructor it doesn't know, and writes it back as it came" $ do
            let triangle = encode (TriangleV2 1 2 3)
            decode @(Kept Shape) triangle `shouldBe` Right (Unknown triangle)
            fmap encode (decode @(Kept Shape) triangle) `shouldBe` Right triangle
            decode (encode (Circle 1)) `shouldBe` Right (Known (Circle 1))
        it "leaves out constructors it doesn't know from a list" $
            fmap unSkipping (decode @(Skipping 10 Shape)
                (encode (fromJust (skipping @10 [CircleV2 1, TriangleV2 1 2 3, PointV2]))))
                `shouldBe` Right [Circle 1, Point]

    describe "shortest forms" $ do
        it "are only required when asked for" $ do
            decode @Word8 (bytes [0xcc, 5]) `shouldBe` Right 5
            decodeWith @Word8 strict (bytes [0xcc, 5]) `shouldSatisfy` isLeft
            decodeWith @Word8 strict (bytes [0xcc, 200]) `shouldBe` Right 200
        it "apply to lengths too" $ do
            decode @(MaxBytes 10) (bytes [0xc5, 0, 1, 0x41]) `shouldSatisfy` isRight
            decodeWith @(MaxBytes 10) strict (bytes [0xc5, 0, 1, 0x41]) `shouldSatisfy` isLeft

    describe "validate" $ do
        it "accepts fields added later at the end" $
            validate (schemaOf (Proxy @TwoV3)) `shouldBe` []
        it "rejects a Maybe of a Maybe" $
            validate (schemaOf (Proxy @(Maybe (Maybe Word8)))) `shouldSatisfy` (not . null)
        it "rejects a plain field after one added later" $
            validate (schemaOf (Proxy @Bad)) `shouldSatisfy` (not . null)

isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)

isRight :: Either a b -> Bool
isRight = not . isLeft
