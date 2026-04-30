module Main (main) where

import Test.Hspec
import qualified ColorContrastSpec
import qualified RGBASpec

main :: IO ()
main = hspec $ do 
  ColorContrastSpec.spec
  RGBASpec.spec
