{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
module RGBA where


import Data.Word
import Data.Char
import Numeric

type CComponent = Word8

data RGBA
  = RGBA
  { _red   :: CComponent
  , _green :: CComponent
  , _blue  :: CComponent
  , _alpha :: Float
  }
  deriving (Show, Eq)

mkColor :: CComponent -> CComponent -> CComponent -> RGBA
mkColor r g b = RGBA r g b 1

isRGB :: String -> Bool
isRGB c = length c == 6 && all isHexDigit c


str2rgba :: String -> Maybe RGBA
str2rgba ('#':color) = str2rgba color
str2rgba color =
  if isRGB color

  then
    let
      pairWith fun (x:y:rest) = fun x y : pairWith fun rest
      pairWith _ [] = []
      pairWith _ _ = error "this shouldn't happen"

      [r, g, b] = pairWith (\x y -> fst . head . readHex $ [x, y] ) color

    in Just $ RGBA r g b 1
  else Nothing

