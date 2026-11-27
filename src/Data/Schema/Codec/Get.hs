{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Reading MessagePack values from a strict 'ByteString'.
--
-- Every claimed length is checked against the bytes left before it's used,
-- and values are skipped without recursion.
module Data.Schema.Codec.Get
    ( Get
    , Config (..)
    , defaultConfig
    , DecodeError (..)
    , runGet
    , malformed
    , unknownTag
    , lookAhead
    , peekByte
    , getNil
    , getBool
    , getUint
    , getInt
    , getBinHeader
    , getStrHeader
    , getArrayHeader
    , getBytes
    , skipValue
    , captureValue
    ) where

import           Control.Monad          (when)
import           Data.Bits              (shiftL, (.|.))
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Unsafe as BS
import           Data.Int               (Int16, Int32, Int64, Int8)
import           Data.Schema.Codec.Put  (intSize)
import           Data.Word              (Word64, Word8)

newtype Config = Config
    { configShortestOnly :: Bool
      -- ^ Reject integers and lengths not written in their shortest form.
    }
    deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config { configShortestOnly = False }

data DecodeError
    = UnknownTag Word64
    | Malformed String
    deriving (Eq, Show)

newtype Get a = Get
    { unGet :: Config -> BS.ByteString -> Int -> Either DecodeError (a, Int) }

instance Functor Get where
    fmap f (Get g) = Get $ \c bs off -> fmap (\(x, off') -> (f x, off')) (g c bs off)

instance Applicative Get where
    pure x = Get $ \_ _ off -> Right (x, off)
    Get f <*> Get x = Get $ \c bs off -> do
        (f', off') <- f c bs off
        (x', off'') <- x c bs off'
        pure (f' x', off'')

instance Monad Get where
    Get x >>= f = Get $ \c bs off -> do
        (x', off') <- x c bs off
        unGet (f x') c bs off'

-- | Reads a value that must take up all of the bytes.
runGet :: Config -> Get a -> BS.ByteString -> Either DecodeError a
runGet c g bs = do
    (x, off) <- unGet g c bs 0
    when (off /= BS.length bs) $ Left (Malformed "bytes after the value")
    pure x

malformed :: String -> Get a
malformed msg = Get $ \_ _ _ -> Left (Malformed msg)

unknownTag :: Word64 -> Get a
unknownTag tag = Get $ \_ _ _ -> Left (UnknownTag tag)

config :: Get Config
config = Get $ \c _ off -> Right (c, off)

-- | Runs a reader without consuming any input.
lookAhead :: Get a -> Get a
lookAhead (Get g) = Get $ \c bs off -> fmap (\(x, _) -> (x, off)) (g c bs off)

remaining :: Get Int
remaining = Get $ \_ bs off -> Right (BS.length bs - off, off)

offset :: Get Int
offset = Get $ \_ _ off -> Right (off, off)

input :: Get BS.ByteString
input = Get $ \_ bs off -> Right (bs, off)

getBytes :: Int -> Get BS.ByteString
getBytes n = Get $ \_ bs off ->
    if n < 0 || n > BS.length bs - off
        then Left (Malformed "not enough bytes")
        else Right (BS.take n (BS.drop off bs), off + n)

peekByte :: Get Word8
peekByte = Get $ \_ bs off ->
    if off < BS.length bs
        then Right (BS.unsafeIndex bs off, off)
        else Left (Malformed "not enough bytes")

getByte :: Get Word8
getByte = peekByte <* getBytes 1

bigEndian :: Int -> Get Word64
bigEndian n = BS.foldl' (\acc b -> acc `shiftL` 8 .|. fromIntegral b) 0 <$> getBytes n

getNil :: Get ()
getNil = getByte >>= \case
    0xc0 -> pure ()
    _    -> malformed "not nil"

getBool :: Get Bool
getBool = getByte >>= \case
    0xc2 -> pure False
    0xc3 -> pure True
    _    -> malformed "not a bool"

-- | Any integer. With 'configShortestOnly', only in its shortest form.
getInteger :: Get Integer
getInteger = do
    start <- offset
    n <- getByte >>= \case
        b | b < 0x80  -> pure (fromIntegral b)
          | b >= 0xe0 -> pure (fromIntegral b - 0x100)
        0xcc -> fromIntegral <$> bigEndian 1
        0xcd -> fromIntegral <$> bigEndian 2
        0xce -> fromIntegral <$> bigEndian 4
        0xcf -> fromIntegral <$> bigEndian 8
        0xd0 -> fromIntegral . (fromIntegral :: Word64 -> Int8) <$> bigEndian 1
        0xd1 -> fromIntegral . (fromIntegral :: Word64 -> Int16) <$> bigEndian 2
        0xd2 -> fromIntegral . (fromIntegral :: Word64 -> Int32) <$> bigEndian 4
        0xd3 -> fromIntegral . (fromIntegral :: Word64 -> Int64) <$> bigEndian 8
        _    -> malformed "not an integer"
    end <- offset
    shortestOnly <- configShortestOnly <$> config
    when (shortestOnly && end - start /= intSize n) $
        malformed "integer not in its shortest form"
    pure n

getUint :: Get Word64
getUint = getInteger >>= \n ->
    if n >= 0 && n <= fromIntegral (maxBound :: Word64)
        then pure (fromIntegral n)
        else malformed "not an unsigned integer"

getInt :: Get Int64
getInt = getInteger >>= \n ->
    if n >= fromIntegral (minBound :: Int64) && n <= fromIntegral (maxBound :: Int64)
        then pure (fromIntegral n)
        else malformed "integer out of range"

-- | A length of @bytes@ bytes. In the shortest form it's at least @least@,
-- since anything shorter fits a smaller form.
getLength :: Int -> Int -> Get Int
getLength bytes least = do
    n <- fromIntegral <$> bigEndian bytes
    shortestOnly <- configShortestOnly <$> config
    when (shortestOnly && n < least) $
        malformed "length not in its shortest form"
    pure n

getBinHeader :: Get Int
getBinHeader = getByte >>= \case
    0xc4 -> getLength 1 0
    0xc5 -> getLength 2 0x100
    0xc6 -> getLength 4 0x10000
    _    -> malformed "not a byte string"

getStrHeader :: Get Int
getStrHeader = getByte >>= \case
    b | b >= 0xa0 && b < 0xc0 -> pure (fromIntegral b - 0xa0)
    0xd9 -> getLength 1 32
    0xda -> getLength 2 0x100
    0xdb -> getLength 4 0x10000
    _    -> malformed "not a string"

-- | The number of elements, checked against the bytes left.
getArrayHeader :: Get Int
getArrayHeader = do
    n <- getByte >>= \case
        b | b >= 0x90 && b < 0xa0 -> pure (fromIntegral b - 0x90)
        0xdc -> getLength 2 16
        0xdd -> getLength 4 0x10000
        _    -> malformed "not an array"
    left <- remaining
    when (n > left) $ malformed "array longer than its bytes"
    pure n

-- | Skips one value of any type. Nested values are counted, not recursed into,
-- so deep nesting can't overflow the stack.
skipValue :: Get ()
skipValue = go (1 :: Int)
  where
    go 0 = pure ()
    go pending = do
        more <- getByte >>= \case
            b | b < 0x80 || b >= 0xe0 -> pure 0
              | b < 0x90 -> pure (2 * (fromIntegral b - 0x80))
              | b < 0xa0 -> pure (fromIntegral b - 0x90)
              | b < 0xc0 -> 0 <$ getBytes (fromIntegral b - 0xa0)
            0xc0 -> pure 0
            0xc2 -> pure 0
            0xc3 -> pure 0
            0xc4 -> 0 <$ (fromIntegral <$> bigEndian 1 >>= getBytes)
            0xc5 -> 0 <$ (fromIntegral <$> bigEndian 2 >>= getBytes)
            0xc6 -> 0 <$ (fromIntegral <$> bigEndian 4 >>= getBytes)
            0xc7 -> 0 <$ (fromIntegral <$> bigEndian 1 >>= getBytes . (+ 1))
            0xc8 -> 0 <$ (fromIntegral <$> bigEndian 2 >>= getBytes . (+ 1))
            0xc9 -> 0 <$ (fromIntegral <$> bigEndian 4 >>= getBytes . (+ 1))
            0xca -> 0 <$ getBytes 4
            0xcb -> 0 <$ getBytes 8
            0xcc -> 0 <$ getBytes 1
            0xcd -> 0 <$ getBytes 2
            0xce -> 0 <$ getBytes 4
            0xcf -> 0 <$ getBytes 8
            0xd0 -> 0 <$ getBytes 1
            0xd1 -> 0 <$ getBytes 2
            0xd2 -> 0 <$ getBytes 4
            0xd3 -> 0 <$ getBytes 8
            0xd4 -> 0 <$ getBytes 2
            0xd5 -> 0 <$ getBytes 3
            0xd6 -> 0 <$ getBytes 5
            0xd7 -> 0 <$ getBytes 9
            0xd8 -> 0 <$ getBytes 17
            0xd9 -> 0 <$ (fromIntegral <$> bigEndian 1 >>= getBytes)
            0xda -> 0 <$ (fromIntegral <$> bigEndian 2 >>= getBytes)
            0xdb -> 0 <$ (fromIntegral <$> bigEndian 4 >>= getBytes)
            0xdc -> fromIntegral <$> bigEndian 2
            0xdd -> fromIntegral <$> bigEndian 4
            0xde -> (2 *) . fromIntegral <$> bigEndian 2
            0xdf -> (2 *) . fromIntegral <$> bigEndian 4
            _    -> malformed "invalid byte"
        let pending' = pending - 1 + more
        left <- remaining
        when (pending' > left) $ malformed "more values than bytes"
        go pending'

-- | Gets the bytes of the next value without decoding it.
captureValue :: Get BS.ByteString
captureValue = do
    start <- offset
    skipValue
    end <- offset
    BS.take (end - start) . BS.drop start <$> input
