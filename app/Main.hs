module Main where

import RGBA
import ColorContrast


main :: IO ()
main = do
  let c1 = str2rgba "#000000"
  let c2 = str2rgba "#757575"
  let contrast = checkContrast <$> c1 <*> c2
  case contrast of
    Nothing -> putStrLn "Please check the values provided"
    Just ratio -> putStrLn $ showString "The contrast ratio is: " . shows (fromRational @Double ratio) $ ":1"

