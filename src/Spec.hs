module Spec where
import PdePreludat
import Library
import Test.Hspec

correrTests :: IO ()
correrTests = hspec $ do
    describe "TESTS" $ do 
        it "el vuelo [pintura,peluche,torta] con un nivel de magia 4 solo es llevable el peluche" $ do
            llevables 4 [pintura,peluche,torta] `shouldBe` [peluche]
        it "la pintura no es protegible con magia 3" $ do 
            protegible 3 pintura `shouldBe` False
        it "el recargo de la pintura con nivel de magia 2 y dia lluvioso es 38" $ do 
            recargo Llueve 2 pintura `shouldBe` 38
        it "la pintura es afortunada" $ do 
            esAfortunado pintura `shouldBe` True 
        it "el peluche es accesible" $ do 
            esAccesible peluche `shouldBe` True 
        it "del vuelo [pintura,peluche,torta] ninguno es dificil de maniobrar" $ do 
            dificilesDeManiobrar [pintura,peluche,torta] `shouldBe` []
        it "si aliviano al peluche el peso queda 0" $ do 
            peso (alivianar peluche) `shouldBe` 0 
        it "si le hago el hechizo de paciencia al peluche deja de ser urgente" $ do
            esUrgente (hechizoDePaciencia peluche) `shouldBe` False 