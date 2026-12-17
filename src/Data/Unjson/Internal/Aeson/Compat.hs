module Data.Unjson.Internal.Aeson.Compat
  ( module Map
  , fromText
  , toText
  , convertPair
  , LazyKeyMap
  , testErrorMessage
  , fromString
  , toString
  , lazyKeyMapFromList
  ) where

import Data.Aeson.KeyMap as Map
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.Types as A
import qualified Data.Text as T

fromText :: T.Text -> K.Key
fromText = K.fromText

toText :: K.Key -> T.Text
toText = K.toText

fromString :: String -> K.Key
fromString = K.fromString

toString :: K.Key -> String
toString = K.toString

convertPair :: (T.Text, A.Value) -> A.Pair
convertPair (t, v) = (K.fromText t, v)

type LazyKeyMap = KeyMap

testErrorMessage :: T.Text
testErrorMessage = "Error in $: parsing KeyMap failed, expected Object, but encountered String"

lazyKeyMapFromList :: [(K.Key, v)] -> Map.KeyMap v
lazyKeyMapFromList = Map.fromList
