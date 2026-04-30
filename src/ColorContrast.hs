{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE LexicalNegation #-}

module ColorContrast where

import RGBA
import Data.Ratio

rgba2rgb :: RGBA -> RGBA -> RGBA
rgba2rgb fg bg = RGBA {_red=r, _green=g, _blue=b, _alpha=1}
  where
  f a fc bc = round $ (1 - a) * fromIntegral bc + a * fromIntegral fc
  r = f fg._alpha fg._red   bg._red
  g = f fg._alpha fg._green bg._green
  b = f fg._alpha fg._blue  bg._blue


type CRatio a = (RealFrac a, Floating a)

tenN :: Int -> Rational -> Rational
tenN n
 | n >= 0 = (* 10 ^ n)
 | n <  0 = (/ 10 ^ (-n))
 | otherwise = error "this shouldn't happen"

decN :: Int -> Rational -> Rational
decN n = (tenN . negate $ n) . fromIntegral @Integer . floor . tenN n

dec2 :: Rational -> Rational
dec2 = decN 2

getsRGB :: CComponent -> Rational
getsRGB x = let
  c =  fromIntegral @CComponent @Integer x % 255
  in
    if   c < 0.03928
    then c / (1292 % 100)
    else ((fromRational (c + 0.055) / 1.055) ** 2.4 :: Double) `approxRational` 0.000001

getL :: RGBA -> Rational
getL (RGBA r g b _) = 2126 % 10000 * getsRGB r + 7152 % 10000 * getsRGB g + 722 % 10000 * getsRGB b
--                    0.2126 * getsRGB r + 0.7152 * getsRGB g + 0.0722 * getsRGB b

checkContrast :: RGBA -> RGBA -> Rational
checkContrast fg bg = let
  fMod = rgba2rgb fg bg
  l1 = getL fMod
  l2 = getL bg

  in dec2 $ (max l1 l2 + 0.05) / (min l1 l2 + 0.05)

