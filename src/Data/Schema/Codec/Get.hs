{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StrictData                 #-}
-- | Wrap msgpack-binary getters to add codec errors and check shortest forms.
module Data.Schema.Codec.Get
    ( Get
    , Config (..)
    , defaultConfig
    , DecodeError (..)
    , runGet
    , decodeBytes
    , rethrow
    , malformed
    , unknownTag
    , lookAhead
    , peekHeader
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

import           Control.Monad              (unless, when)
import           Control.Monad.Trans.Class  (lift)
import           Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import           Control.Monad.Trans.Reader (ReaderT (..), asks)
import qualified Data.Binary.Get            as B
import qualified Data.Binary.Put            as B
import qualified Data.ByteString            as BS
import qualified Data.ByteString.Lazy       as BL
import           Data.Int                   (Int64)
import qualified Data.MessagePack           as MP
import           Data.Word                  (Word64)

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

newtype Get a = Get (ReaderT Config (ExceptT DecodeError B.Get) a)
    deriving (Functor, Applicative, Monad)

unGet :: Get a -> Config -> B.Get (Either DecodeError a)
unGet (Get g) = runExceptT . runReaderT g

-- | Reads a value that must take up all of the bytes.
runGet :: Config -> Get a -> BS.ByteString -> Either DecodeError a
runGet c g bs =
    case B.runGetOrFail (unGet g c) (BL.fromStrict bs) of
        Left (_, _, msg) -> Left (Malformed msg)
        Right (rest, _, result) -> do
            x <- result
            unless (BL.null rest) $ Left (Malformed "bytes after the value")
            pure x

-- | Decode a value from captured bytes using the current config.
decodeBytes :: Get a -> BS.ByteString -> Get (Either DecodeError a)
decodeBytes g bs = Get $ asks $ \c -> runGet c g bs

-- | Fail with an error from 'decodeBytes'.
rethrow :: DecodeError -> Get a
rethrow (UnknownTag tag) = unknownTag tag
rethrow (Malformed msg)  = malformed msg

binary :: B.Get a -> Get a
binary = Get . lift . lift

malformed :: String -> Get a
malformed = Get . lift . throwE . Malformed

unknownTag :: Word64 -> Get a
unknownTag = Get . lift . throwE . UnknownTag

-- | Runs a reader without consuming any input.
lookAhead :: Get a -> Get a
lookAhead g = Get $ ReaderT $ ExceptT . B.lookAhead . unGet g

peekHeader :: Get MP.Header
peekHeader = binary $ B.lookAhead MP.getHeader

-- | Read with @get@. With 'configShortestOnly', @put@ must write the value in
-- the same number of bytes.
shortest :: (a -> B.Put) -> B.Get a -> Get a
shortest put get = do
    start <- binary B.bytesRead
    x <- binary get
    end <- binary B.bytesRead
    shortestOnly <- Get $ asks configShortestOnly
    when (shortestOnly && end - start /= BL.length (B.runPut (put x))) $
        malformed "not in its shortest form"
    pure x

getNil :: Get ()
getNil = binary MP.getNil

getBool :: Get Bool
getBool = binary MP.getBool

getUint :: Get Word64
getUint = shortest MP.putWord MP.getWord

getInt :: Get Int64
getInt = shortest MP.putInt MP.getInt

getBinHeader :: Get Int
getBinHeader = shortest MP.putBinHeader MP.getBinHeader

getStrHeader :: Get Int
getStrHeader = shortest MP.putStrHeader MP.getStrHeader

-- | The number of elements.
getArrayHeader :: Get Int
getArrayHeader = shortest MP.putArrayHeader MP.getArrayHeader

getBytes :: Int -> Get BS.ByteString
getBytes = binary . B.getByteString

skipValue :: Get ()
skipValue = binary MP.skipObject

-- | Capture raw bytes for the next value without decoding.
captureValue :: Get BS.ByteString
captureValue = binary MP.getRawObject
