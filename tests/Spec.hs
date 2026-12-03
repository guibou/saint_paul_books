{-# LANGUAGE OverloadedStrings #-}

import Books (Metadata (..), cleanTitle, extractMetadata)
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
  describe "extractMetadata" $ do
    it "title / author" $ do
      extractMetadata "Ce coquin de cocker [Texte imprim\233] / Roba" `shouldBe` Metadata {title = "Ce coquin de cocker", serie = Nothing, tome = Nothing}
    it "title / author ; misc" $ do
      extractMetadata "Le Poison de la vengeance [Texte imprim\233] / Robin Hobb ; trad. de l'anglais par A. Mousnier-Lompr\233" `shouldBe` Metadata {title = "Le Poison de la vengeance", tome = Nothing, serie = Nothing}
    it "Serie : Title / author ; misc" $ do
      extractMetadata "Demon Slayer [Texte imprim\233] : Kimetsu no yaiba / GOT\212GE Koyoharu ; [traduit du japonais par Arnaud Takahashi]" `shouldBe` Metadata {title = "Kimetsu no yaiba", serie = Just "Demon Slayer", tome = Nothing}
    it "title. tome" $ do
      extractMetadata "Triple Galop  [Texte imprim\233]. tome 16" `shouldBe` Metadata {title = "Triple Galop", tome = Just 16, serie = Nothing}
    it "title. tome (without tome) / author" $ do
      extractMetadata "Serial player [Texte imprim\233]. 14 / Midam" `shouldBe` Metadata {title = "Serial player", tome = Just 14, serie = Nothing}
    it "title . Tome / author" $ do
      extractMetadata "Triple galop [Texte imprim\233]. Tome 3 / sc\233nario & dessins, du Peloux ; Alexandre Amouriq & Mirabelle couleurs" `shouldBe` Metadata {title = "Triple galop", tome = Just 3, serie = Nothing}
