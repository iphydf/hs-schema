{-# LANGUAGE DeriveFoldable     #-}
{-# LANGUAGE DeriveFunctor      #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DeriveTraversable  #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia        #-}
{-# LANGUAGE FlexibleInstances  #-}
{-# LANGUAGE StrictData         #-}
module Data.Schema.Type
    ( SchemaF (..)
    , Schema
    , Type (..)
    , UnknownRule (..)
    , sumType
    , prodType
    ) where

import           Control.Applicative          ((<|>))
import           Data.Fix                     (Fix (..))
import           Data.Functor.Classes         (Eq1, Read1, Show1)
import           Data.Functor.Classes.Generic (FunctorClassesDefault (..))
import           Data.Word                    (Word64)
import           GHC.Generics                 (Generic, Generic1)


data Type
    = TyBool
    | TyWord8
    | TyWord16
    | TyWord32
    | TyWord64
    | TyInt8
    | TyInt16
    | TyInt32
    | TyInt64
    | TyBin
    | TyFixedBin Int
    | TyMaxBin Int
    | TyText
    | TyMaxText Int
    | TyName String
    deriving (Show, Read, Eq)

-- | Rule for unknown tags of a sum.
data UnknownRule
    = Reject
    | Skip
    | Keep
    deriving (Show, Read, Eq)

type DatatypeName = (String, String)

data SchemaF a
    = Empty
    | Atom Type
    | List a
    | ListMax Int a
    | Optional a

    | Prod [a]
    | Field String a
    | AddedIn Int a
    | RetiredField

    | Sum (Maybe DatatypeName) [a]
    | Con String a
    | Tag Word64 a
      -- ^ The wire tag of a constructor, when different from the position.
    | OnUnknown UnknownRule a
    | Newtype (Maybe DatatypeName) a

    | Module String [a]
    | Schema [a]
    deriving (Show, Read, Eq, Generic, Generic1, Functor, Foldable, Traversable)
    deriving (Show1, Read1, Eq1) via FunctorClassesDefault SchemaF

type Schema = Fix SchemaF

instance Semigroup Schema where
    (<>) = sumType

sumType :: Schema -> Schema -> Schema
sumType (Fix (Sum da a)) (Fix (Sum db b)) = Fix $ Sum (da <|> db) (a ++ b)
sumType (Fix (Sum da a)) b                = Fix $ Sum da (a ++ [b])
sumType a (Fix (Sum db b))                = Fix $ Sum db (a : b)
sumType a b                               = Fix $ Sum Nothing [a, b]

prodType :: Schema -> Schema -> Schema
prodType (Fix (Prod a)) (Fix (Prod b)) = Fix $ Prod (a ++ b)
prodType (Fix (Prod a)) b              = Fix $ Prod (a ++ [b])
prodType a (Fix (Prod b))              = Fix $ Prod (a : b)
prodType a b                           = Fix $ Prod [a, b]
