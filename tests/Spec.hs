{-# LANGUAGE OverloadedStrings #-}

import Books (cleanTitle)
import Test.Syd

main :: IO ()
main = sydTest $ do
  describe "clean title" $ do
    it "title / author" $ do
      cleanTitle "Ce coquin de cocker [Texte imprim\233] / Roba" `shouldBe` "Ce coquin de cocker"
    it "title / author ; misc" $ do
      cleanTitle "Le Poison de la vengeance [Texte imprim\233] / Robin Hobb ; trad. de l'anglais par A. Mousnier-Lompr\233" `shouldBe` "Le Poison de la vengeance"
    it "Serie : Title / author ; misc" $ do
      cleanTitle "Demon Slayer [Texte imprim\233] : Kimetsu no yaiba / GOT\212GE Koyoharu ; [traduit du japonais par Arnaud Takahashi]" `shouldBe` "Demon Slayer"
    it "title. tome" $ do
      cleanTitle "Triple Galop  [Texte imprim\233]. tome 16" `shouldBe` "Triple Galop"
    it "title. tome (without tome) / author" $ do
      cleanTitle "Serial player [Texte imprim\233]. 14 / Midam" `shouldBe` "Serial player"
    it "title . Tome / author" $ do
      cleanTitle "Triple galop [Texte imprim\233]. Tome 3 / sc\233nario & dessins, du Peloux ; Alexandre Amouriq & Mirabelle couleurs" `shouldBe` "Triple galop"
