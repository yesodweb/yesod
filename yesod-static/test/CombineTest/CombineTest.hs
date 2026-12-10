
{-# LANGUAGE OverloadedStrings, QuasiQuotes, TemplateHaskell, TypeFamilies #-}
module CombineTest.CombineTest (specs) where

import CombineTest.StaticFiles
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Hspec (Spec)
import Yesod.Core
import Yesod.Static
import Yesod.Test

data App = App { getStatic :: Static }

mkYesod "App" [parseRoutes|
/static StaticR Static getStatic
/dev    DevR  GET
/prod   ProdR GET
|]

instance Yesod App

getDevR :: Handler Html
getDevR = defaultLayout $ do
  $(combineStylesheets' True settings 'StaticR [css_a_css, css_b_css])
  $(combineScripts' True settings 'StaticR [js_a_js, js_b_js])

getProdR :: Handler Html
getProdR = defaultLayout $ do
  $(combineStylesheets' False settings 'StaticR [css_a_css, css_b_css])
  $(combineScripts' False settings 'StaticR [js_a_js, js_b_js])

-- | The link of the elements that the query finds, from @/static/@ on.
staticLinkOf :: Text -> YesodExample App Text
staticLinkOf query = do
    html <- TE.decodeUtf8 . BL.toStrict . mconcat <$> htmlQuery query
    return $ T.takeWhile (/= '"') $ snd $ T.breakOn "/static/" html

aCss, bCss, aJs, bJs :: String
aCss = ".combine-test-a { color: red }\n"
bCss = ".combine-test-b { color: blue }\n"
aJs = "var combineTestScript = 'a';\n"
bJs = "var combineTestScript = 'b';\n"

specs :: Spec
specs = yesodSpecWithSiteGenerator (App <$> static "test/combine_statics") $ do
    ydescribe "combineStylesheets' and combineScripts'" $ do
        yit "link every file on its own in development" $ do
            get DevR
            statusIs 200
            htmlCount "link[rel=stylesheet]" 2
            htmlCount "script[src]" 2

            get $ StaticR css_a_css
            bodyEquals aCss
            get $ StaticR css_b_css
            bodyEquals bCss
            get $ StaticR js_a_js
            bodyEquals aJs
            get $ StaticR js_b_js
            bodyEquals bJs

        yit "link one file of each kind in production, the files one after another" $ do
            get ProdR
            statusIs 200
            htmlCount "link[rel=stylesheet]" 1
            htmlCount "script[src]" 1
            stylesheet <- staticLinkOf "link[rel=stylesheet]"
            script <- staticLinkOf "script[src]"

            get stylesheet
            bodyEquals $ aCss ++ bCss
            get script
            bodyEquals $ aJs ++ bJs
