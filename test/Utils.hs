module Utils 
( justRGB, generateValid
, showNibbleS, compose

, clamp, showHex, isHexDigit
, Word8, (.&.)
) where

import Data.Bits

import Data.Word
import Numeric (showHex)
import RGBA (mkColor, RGBA)
import Data.Ord (clamp)
import Data.Char (isHexDigit)

justRGB :: Word8 -> Word8 -> Word8 -> Maybe RGBA
justRGB r g b = Just $ mkColor r g b

type StringS = String -> String

generateValid :: Word8 -> Word8 -> Word8 -> String
generateValid r g b = hexStrS r . hexStrS g . hexStrS b $ ""
  where
  hexStrS :: Word8 -> StringS
  hexStrS n = if n >= 16 then showHex n else showString "0" . showHex n

showNibbleS :: Word8 -> ShowS
showNibbleS = showHex . (0xF .&.)

compose :: [a -> a] -> a -> a 
compose = foldr (.) id
