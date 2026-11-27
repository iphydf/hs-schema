{-# LANGUAGE StrictData #-}
-- | Writing MessagePack values in their shortest form.
module Data.Schema.Codec.Put
    ( putNil
    , putBool
    , putUint
    , putInt
    , putBinHeader
    , putStrHeader
    , putArrayHeader
    , intSize
    ) where

import           Data.ByteString.Builder (Builder, int16BE, int32BE, int64BE,
                                          int8, word16BE, word32BE, word64BE,
                                          word8)
import           Data.Int                (Int64)
import           Data.Word               (Word64)

putNil :: Builder
putNil = word8 0xc0

putBool :: Bool -> Builder
putBool False = word8 0xc2
putBool True  = word8 0xc3

putUint :: Word64 -> Builder
putUint n
    | n < 0x80        = word8 (fromIntegral n)
    | n < 0x100       = word8 0xcc <> word8 (fromIntegral n)
    | n < 0x10000     = word8 0xcd <> word16BE (fromIntegral n)
    | n < 0x100000000 = word8 0xce <> word32BE (fromIntegral n)
    | otherwise       = word8 0xcf <> word64BE n

putInt :: Int64 -> Builder
putInt n
    | n >= 0           = putUint (fromIntegral n)
    | n >= -32         = int8 (fromIntegral n)
    | n >= -0x80       = word8 0xd0 <> int8 (fromIntegral n)
    | n >= -0x8000     = word8 0xd1 <> int16BE (fromIntegral n)
    | n >= -0x80000000 = word8 0xd2 <> int32BE (fromIntegral n)
    | otherwise        = word8 0xd3 <> int64BE n

-- | Number of bytes in the shortest form of an integer.
intSize :: Integer -> Int
intSize n
    | n >= 0x100000000  = 9
    | n >= 0x10000      = 5
    | n >= 0x100        = 3
    | n >= 0x80         = 2
    | n >= -32          = 1
    | n >= -0x80        = 2
    | n >= -0x8000      = 3
    | n >= -0x80000000  = 5
    | otherwise         = 9

putBinHeader :: Int -> Builder
putBinHeader n
    | n < 0x100   = word8 0xc4 <> word8 (fromIntegral n)
    | n < 0x10000 = word8 0xc5 <> word16BE (fromIntegral n)
    | otherwise   = word8 0xc6 <> word32BE (fromIntegral n)

putStrHeader :: Int -> Builder
putStrHeader n
    | n < 32      = word8 (0xa0 + fromIntegral n)
    | n < 0x100   = word8 0xd9 <> word8 (fromIntegral n)
    | n < 0x10000 = word8 0xda <> word16BE (fromIntegral n)
    | otherwise   = word8 0xdb <> word32BE (fromIntegral n)

putArrayHeader :: Int -> Builder
putArrayHeader n
    | n < 16      = word8 (0x90 + fromIntegral n)
    | n < 0x10000 = word8 0xdc <> word16BE (fromIntegral n)
    | otherwise   = word8 0xdd <> word32BE (fromIntegral n)
