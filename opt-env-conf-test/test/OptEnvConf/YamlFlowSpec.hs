{-# LANGUAGE OverloadedStrings #-}

module OptEnvConf.YamlFlowSpec (spec) where

import Data.Aeson as JSON
import Data.GenValidity.Aeson ()
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Yaml
import OptEnvConf.YamlFlow
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec =
  describe "renderYamlFlow" $ do
    it "renders a value that YAML reads back as that value" $
      forAllValid $ \v -> do
        let rendered = renderYamlFlow v
        context rendered $
          case Yaml.decodeEither' (TE.encodeUtf8 (T.pack rendered)) of
            Left err -> expectationFailure (Yaml.prettyPrintParseException err)
            Right v' -> v' `shouldBe` (v :: JSON.Value)

    it "renders a value on a single line" $
      forAllValid $ \v ->
        renderYamlFlow v `shouldNotSatisfy` elem '\n'

    it "renders a plain string without quotes" $
      renderYamlFlow (String "sync-session.dat") `shouldBe` "sync-session.dat"

    it "renders a string that reads as a boolean with quotes" $
      renderYamlFlow (String "yes") `shouldBe` "\"yes\""

    it "renders a string that reads as a number with quotes" $
      renderYamlFlow (String "5") `shouldBe` "\"5\""

    it "renders a list in flow style" $
      renderYamlFlow (toJSON [1, 2, 3 :: Int]) `shouldBe` "[1, 2, 3]"

    it "renders an object in flow style" $
      renderYamlFlow
        ( object
            [ "period" .= (3600 :: Int),
              "names" .= ["a, b" :: String, "c"]
            ]
        )
        `shouldBe` "{names: [\"a, b\", c], period: 3600}"
