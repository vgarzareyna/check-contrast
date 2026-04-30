module RGBASpec where

import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck hiding ((.&.))

import Utils
import RGBA

spec :: Spec
spec = describe "RGBA" spec_str2rgba

spec_str2rgba :: Spec
spec_str2rgba = describe "str2rgba :: String -> Maybe RGBA" $ do

  prop "given just the code (6 hex digits, no '#') the result is correct" $
    \r g b ->
      str2rgba (generateValid r g b) === justRGB r g b

  prop "given just the code (6 hex digits, with '#') the result is equal than without the '#'" $
    \r g b ->
      str2rgba ('#' : generateValid r g b) === str2rgba (generateValid r g b)

  prop "given just the code (>6 hex digits, no '#') the result is `Nothing`" $ \c0 c r g b ->
    str2rgba (compose (map showNibbleS (c0:c)) $ generateValid r g b) === Nothing

  prop "given just the code (<6 hex digits, no '#') the result is `Nothing`" $ \n r g b ->
    str2rgba (drop (clamp (1,6) n) (generateValid r g b)) === Nothing

  prop "given just the code (1 non-hex digits, no '#') the result is `Nothing`" $
    \m c r g b ->
      let
        n = fromIntegral @Word8 @Integer $ m .&. 0b111
        code = generateValid r g b
        fstPt = take (fromIntegral n) code
        sndPt = drop (fromIntegral n + 1) code

      in 0 <= n && n < 6 && (not . isHexDigit $ c) ==>
        str2rgba (fstPt ++ [c] ++ sndPt) `shouldNotBe` str2rgba code

