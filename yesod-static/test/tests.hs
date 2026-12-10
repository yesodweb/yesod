{-# LANGUAGE OverloadedStrings #-}

import Test.Hspec
import YesodStaticTest (specs)
import EmbedProductionTest (embedProductionSpecs)
import EmbedDevelTest (embedDevSpecs)
import FileGeneratorTests (fileGenSpecs)
import CombineTest.CombineTest (specs)

main :: IO ()
main = hspec $ do
    YesodStaticTest.specs
    embedProductionSpecs
    embedDevSpecs
    fileGenSpecs
    CombineTest.CombineTest.specs
