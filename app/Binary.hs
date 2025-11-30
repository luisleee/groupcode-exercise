module Binary (Binary (..), fromBool, toBool) where

import Data.Char

newtype Binary = Binary Bool
    deriving (Eq, Ord)

fromBool :: Bool -> Binary
fromBool = Binary

toBool :: Binary -> Bool
toBool (Binary b) = b

instance Show Binary where
    show (Binary True) = "1"
    show (Binary False) = "0"

instance Read Binary where
    readsPrec _ s =
        case dropWhile isSpace s of
            ('0' : r) -> [(Binary False, r)]
            ('1' : r) -> [(Binary True, r)]
            _ -> []

instance Num Binary where
    (Binary a) + (Binary b) = Binary (a /= b)
    (Binary a) * (Binary b) = Binary (a && b)
    negate = id
    abs = id
    signum = id
    fromInteger n = Binary (odd n)
