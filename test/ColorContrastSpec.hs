module ColorContrastSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck

import ColorContrast (checkContrast)
import RGBA (RGBA(RGBA), str2rgba)


spec :: Spec
spec = describe "MyLib" $ do
  spec_checkContrast

spec_checkContrast :: Spec
spec_checkContrast = describe "checkContrast :: RGBA -> RGBA -> Double" $ modifyMaxSuccess (const 2000) $ do
  
  prop "does not produce infinites with alpha=1" $ do
    \(r1,g1,b1) (r2,g2,b2) ->
      not . isInfinite . fromRational @Double $ checkContrast (RGBA r1 g1 b1 1) (RGBA r2 g2 b2 1)
  
  prop "does not produce infinites with variable alpha" $ do
    \(r1,g1,b1,a) (r2,g2,b2) ->
      not . isInfinite . fromRational @Double $ checkContrast (RGBA r1 g1 b1 a) (RGBA r2 g2 b2 1)
  
  describe "works with the given values" $ do 
    it "#000000 | #757575" $ do 
      checkContrast <$> str2rgba "#000000" <*> str2rgba "#757575" `shouldBe` Just 4.55
    
  describe "works with the given values" $ do 
    it "#010203 | #757677" $ checkContrast <$> str2rgba "#010203" <*> str2rgba "#757677" `shouldBe` Just 4.56
    it "#40A0CC | #894F71" $ checkContrast <$> str2rgba "40A0CC" <*> str2rgba "894F71" `shouldBe` Just 2.08
    it "#6F6526 | #14EFC5" $ checkContrast <$> str2rgba "6F6526" <*> str2rgba "14EFC5" `shouldBe` Just 3.97
    it "#A216D6 | #5F7C4C" $ checkContrast <$> str2rgba "A216D6" <*> str2rgba "5F7C4C" `shouldBe` Just 1.23
    it "#A06F31 | #B17765" $ checkContrast <$> str2rgba "A06F31" <*> str2rgba "B17765" `shouldBe` Just 1.18
    it "#AEAA78 | #619BD9" $ checkContrast <$> str2rgba "AEAA78" <*> str2rgba "619BD9" `shouldBe` Just 1.22
    it "#1A7786 | #CF98E9" $ checkContrast <$> str2rgba "1A7786" <*> str2rgba "CF98E9" `shouldBe` Just 2.31
    it "#A6871F | #FEBA97" $ checkContrast <$> str2rgba "A6871F" <*> str2rgba "FEBA97" `shouldBe` Just 2.07
    it "#E0A197 | #B5EBF4" $ checkContrast <$> str2rgba "E0A197" <*> str2rgba "B5EBF4" `shouldBe` Just 1.66
    it "#21D59F | #B852C0" $ checkContrast <$> str2rgba "21D59F" <*> str2rgba "B852C0" `shouldBe` Just 2.21
    it "#11D71B | #EFA2F6" $ checkContrast <$> str2rgba "11D71B" <*> str2rgba "EFA2F6" `shouldBe` Just 1.03
    it "#F950F7 | #255C3C" $ checkContrast <$> str2rgba "F950F7" <*> str2rgba "255C3C" `shouldBe` Just 2.81
    it "#B85034 | #5DCC69" $ checkContrast <$> str2rgba "B85034" <*> str2rgba "5DCC69" `shouldBe` Just 2.43
    it "#7CD3B4 | #524A2D" $ checkContrast <$> str2rgba "7CD3B4" <*> str2rgba "524A2D" `shouldBe` Just 4.98
    it "#9C6C7B | #B0524C" $ checkContrast <$> str2rgba "9C6C7B" <*> str2rgba "B0524C" `shouldBe` Just 1.16
    it "#3862B0 | #DC2714" $ checkContrast <$> str2rgba "3862B0" <*> str2rgba "DC2714" `shouldBe` Just 1.22
    it "#8067C2 | #5FCC8A" $ checkContrast <$> str2rgba "8067C2" <*> str2rgba "5FCC8A" `shouldBe` Just 2.26
    it "#403E7D | #E11D22" $ checkContrast <$> str2rgba "403E7D" <*> str2rgba "E11D22" `shouldBe` Just 1.99
    it "#B8D4AE | #8A3BA8" $ checkContrast <$> str2rgba "B8D4AE" <*> str2rgba "8A3BA8" `shouldBe` Just 3.99
    it "#193BB5 | #4DC348" $ checkContrast <$> str2rgba "193BB5" <*> str2rgba "4DC348" `shouldBe` Just 3.94
    it "#735F8D | #3D5735" $ checkContrast <$> str2rgba "735F8D" <*> str2rgba "3D5735" `shouldBe` Just 1.43
    it "#A32366 | #D77360" $ checkContrast <$> str2rgba "A32366" <*> str2rgba "D77360" `shouldBe` Just 2.17
    it "#47B1F0 | #558242" $ checkContrast <$> str2rgba "47B1F0" <*> str2rgba "558242" `shouldBe` Just 1.89
    it "#FBF316 | #82FC1C" $ checkContrast <$> str2rgba "FBF316" <*> str2rgba "82FC1C" `shouldBe` Just 1.12
    it "#82A846 | #3960E9" $ checkContrast <$> str2rgba "82A846" <*> str2rgba "3960E9" `shouldBe` Just 1.89
    it "#A3F4B9 | #B4194B" $ checkContrast <$> str2rgba "A3F4B9" <*> str2rgba "B4194B" `shouldBe` Just 5.09
    it "#9BD9D0 | #BD5ABD" $ checkContrast <$> str2rgba "9BD9D0" <*> str2rgba "BD5ABD" `shouldBe` Just 2.46
    it "#EF3E24 | #641DA7" $ checkContrast <$> str2rgba "EF3E24" <*> str2rgba "641DA7" `shouldBe` Just 2.36
    it "#80A5AE | #86B031" $ checkContrast <$> str2rgba "80A5AE" <*> str2rgba "86B031" `shouldBe` Just 1.04
    it "#E362B5 | #F97D44" $ checkContrast <$> str2rgba "E362B5" <*> str2rgba "F97D44" `shouldBe` Just 1.2
    it "#7FD529 | #116E95" $ checkContrast <$> str2rgba "7FD529" <*> str2rgba "116E95" `shouldBe` Just 3.1
    it "#7554C3 | #EB2597" $ checkContrast <$> str2rgba "7554C3" <*> str2rgba "EB2597" `shouldBe` Just 1.37
    it "#28B412 | #335CB4" $ checkContrast <$> str2rgba "28B412" <*> str2rgba "335CB4" `shouldBe` Just 2.29
    it "#348B5F | #FDC31F" $ checkContrast <$> str2rgba "348B5F" <*> str2rgba "FDC31F" `shouldBe` Just 2.59
    it "#412D98 | #EF24EF" $ checkContrast <$> str2rgba "412D98" <*> str2rgba "EF24EF" `shouldBe` Just 3
    it "#4DE6B7 | #35AB20" $ checkContrast <$> str2rgba "4DE6B7" <*> str2rgba "35AB20" `shouldBe` Just 1.9
    it "#EAEE82 | #B76265" $ checkContrast <$> str2rgba "EAEE82" <*> str2rgba "B76265" `shouldBe` Just 3.44
    it "#81F711 | #BB3BEF" $ checkContrast <$> str2rgba "81F711" <*> str2rgba "BB3BEF" `shouldBe` Just 3.05
    it "#ED92D2 | #C75DB8" $ checkContrast <$> str2rgba "ED92D2" <*> str2rgba "C75DB8" `shouldBe` Just 1.69
    it "#8D3015 | #784992" $ checkContrast <$> str2rgba "8D3015" <*> str2rgba "784992" `shouldBe` Just 1.23
    it "#F4EB4A | #1696DE" $ checkContrast <$> str2rgba "F4EB4A" <*> str2rgba "1696DE" `shouldBe` Just 2.6
    it "#497CEB | #3A785A" $ checkContrast <$> str2rgba "497CEB" <*> str2rgba "3A785A" `shouldBe` Just 1.33
    it "#DCA06B | #616A67" $ checkContrast <$> str2rgba "DCA06B" <*> str2rgba "616A67" `shouldBe` Just 2.46
    it "#C434EE | #F27F96" $ checkContrast <$> str2rgba "C434EE" <*> str2rgba "F27F96" `shouldBe` Just 1.62
    it "#826CF0 | #63E4E8" $ checkContrast <$> str2rgba "826CF0" <*> str2rgba "63E4E8" `shouldBe` Just 2.57
    it "#15CAE2 | #6C4AF2" $ checkContrast <$> str2rgba "15CAE2" <*> str2rgba "6C4AF2" `shouldBe` Just 2.71
    it "#7829CF | #C49876" $ checkContrast <$> str2rgba "7829CF" <*> str2rgba "C49876" `shouldBe` Just 2.68
    it "#7DCD4F | #457A42" $ checkContrast <$> str2rgba "7DCD4F" <*> str2rgba "457A42" `shouldBe` Just 2.6
    it "#835DF8 | #C0833E" $ checkContrast <$> str2rgba "835DF8" <*> str2rgba "C0833E" `shouldBe` Just 1.34
    it "#29FDF9 | #AEA749" $ checkContrast <$> str2rgba "29FDF9" <*> str2rgba "AEA749" `shouldBe` Just 1.96
    it "#809398 | #1BE0EB" $ checkContrast <$> str2rgba "809398" <*> str2rgba "1BE0EB" `shouldBe` Just 1.97
    it "#D8AABB | #389875" $ checkContrast <$> str2rgba "D8AABB" <*> str2rgba "389875" `shouldBe` Just 1.75
    it "#915321 | #C38360" $ checkContrast <$> str2rgba "915321" <*> str2rgba "C38360" `shouldBe` Just 1.94
    it "#E5487D | #6E8AA7" $ checkContrast <$> str2rgba "E5487D" <*> str2rgba "6E8AA7" `shouldBe` Just 1.05
    it "#5B3F6F | #F4A0E6" $ checkContrast <$> str2rgba "5B3F6F" <*> str2rgba "F4A0E6" `shouldBe` Just 4.61
    it "#803380 | #475891" $ checkContrast <$> str2rgba "803380" <*> str2rgba "475891" `shouldBe` Just 1.13
    it "#309735 | #F15AF1" $ checkContrast <$> str2rgba "309735" <*> str2rgba "F15AF1" `shouldBe` Just 1.33
    it "#63108B | #367336" $ checkContrast <$> str2rgba "63108B" <*> str2rgba "367336" `shouldBe` Just 1.85
    it "#C1C075 | #2CEC75" $ checkContrast <$> str2rgba "C1C075" <*> str2rgba "2CEC75" `shouldBe` Just 1.2
    it "#29AC1F | #4C7174" $ checkContrast <$> str2rgba "29AC1F" <*> str2rgba "4C7174" `shouldBe` Just 1.78
    it "#848B46 | #3FE81E" $ checkContrast <$> str2rgba "848B46" <*> str2rgba "3FE81E" `shouldBe` Just 2.21
    it "#384F74 | #E56591" $ checkContrast <$> str2rgba "384F74" <*> str2rgba "E56591" `shouldBe` Just 2.6
    it "#FF696A | #1A7367" $ checkContrast <$> str2rgba "FF696A" <*> str2rgba "1A7367" `shouldBe` Just 2.02
    it "#835678 | #D16440" $ checkContrast <$> str2rgba "835678" <*> str2rgba "D16440" `shouldBe` Just 1.57
    it "#714FA1 | #4716DC" $ checkContrast <$> str2rgba "714FA1" <*> str2rgba "4716DC" `shouldBe` Just 1.38
    it "#57308D | #7D18CC" $ checkContrast <$> str2rgba "57308D" <*> str2rgba "7D18CC" `shouldBe` Just 1.29

