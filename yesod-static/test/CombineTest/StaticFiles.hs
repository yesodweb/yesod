{-# LANGUAGE TemplateHaskell #-}
module CombineTest.StaticFiles where

import Yesod.Static
import Data.Default (def)
import Data.FileEmbed

$(staticFiles =<< makeRelativeToProject "test/combine_statics/")

settings :: CombineSettings
settings = def { csStaticDir = "test/combine_statics" }
