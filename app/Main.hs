module Main where

import MyLib


main :: IO ()
main = do
  let c1 = str2rgba "#000000"
  let c2 = str2rgba "#757575"

  print $ checkContrast <$> c1 <*> c2

