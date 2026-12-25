{-# LANGUAGE QuasiQuotes #-}

-- | Pure spec asserting that route attributes (@!x@) declared on a /nested
-- parent/ are captured in its flattened 'frParentDetails' (@pdAttrs@), not just
-- on leaves. Operates directly on the parsed 'ResourceTree' decision data — no
-- splicing or codegen — so it pins where in the flattened structure parent
-- attrs land.
module Route.RouteAttrSpec (spec) where

import Yesod.Core
import Test.Hspec
import Yesod.Routes.TH.Types
import Data.Set (Set)
import qualified Data.Set as Set

routeNoAttributes :: [ResourceTree String]
routeNoAttributes = [parseRoutes|
/one OneR:
  /two TwoR:
    /three ThreeR:
      /four FourR POST
  |]

routeWithAttributes :: [ResourceTree String]
routeWithAttributes = [parseRoutes|
/one OneR:
  /two TwoR !x !z:
    /three ThreeR !y:
      /four FourR POST
  |]

routeWithAttributesAfterColon :: [ResourceTree String]
routeWithAttributesAfterColon = [parseRoutes|
/one OneR:
  /two TwoR: !x !z
    /three ThreeR: !y
      /four FourR POST
  |]

routeWithAttributesAroundColon :: [ResourceTree String]
routeWithAttributesAroundColon = [parseRoutes|
/one OneR !x: !y: !key=a:b
  /two TwoR !x: GET
  |]

spec :: Spec
spec = do
    describe "route attrs present" $ do
        it "has no route attrs on parent" $ do
            let parentDetails = concat $ frParentDetails <$> flatten routeNoAttributes
            let attrs = (\detail -> (pdName detail, pdAttrs detail)) <$> parentDetails
            Set.fromList attrs
                `shouldBe`
                    Set.fromList 
                        [ ("OneR", Set.empty)
                        , ("TwoR", Set.empty)
                        , ("ThreeR", Set.empty)
                        ]
        it "has route attrs on parent" $ do
            let parentDetails = concat $ frParentDetails <$> flatten routeWithAttributes
            let attrs = (\detail -> (pdName detail, pdAttrs detail)) <$> parentDetails
            Set.fromList attrs
                `shouldBe`
                    Set.fromList 
                        [ ("OneR", Set.empty)
                        , ("TwoR", Set.fromList ["x", "z"])
                        , ("ThreeR", Set.singleton "y")
                        ]
        it "has route attrs on parent after the colon" $ do
            show routeWithAttributesAfterColon `shouldBe` show routeWithAttributes
        it "has route attrs on both sides of the last colon" $ do
            let parentDetails = concat $ frParentDetails <$> flatten routeWithAttributesAroundColon
            let attrs = (\detail -> (pdName detail, pdAttrs detail)) <$> parentDetails
            attrs `shouldBe` [("OneR", Set.fromList ["x:", "y", "key=a:b"])]
