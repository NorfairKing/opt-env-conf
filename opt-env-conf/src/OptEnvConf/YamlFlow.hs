{-# LANGUAGE LambdaCase #-}

module OptEnvConf.YamlFlow (renderYamlFlow) where

import Data.Aeson as JSON
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Text (encodeToLazyText)
import Data.Foldable (toList)
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Yaml as Yaml

-- | Render a value as YAML on a single line, in flow style.
--
-- Documentation shows default values inline, in tables and usage lines, where
-- the block style that a YAML encoder produces would break the layout.
renderYamlFlow :: JSON.Value -> String
renderYamlFlow = renderValue TopLevel

-- | Where a value is rendered.
--
-- Inside a flow collection, more characters have a special meaning, so a
-- string that contains one is quoted there.
data Context
  = TopLevel
  | InFlowCollection

renderValue :: Context -> JSON.Value -> String
renderValue context = \case
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  n@(Number _) -> renderAsJSON n
  String t -> renderString context t
  Array vs ->
    concat
      [ "[",
        intercalate ", " (map (renderValue InFlowCollection) (toList vs)),
        "]"
      ]
  Object o ->
    concat
      [ "{",
        intercalate
          ", "
          [ concat
              [ renderString InFlowCollection (Key.toText k),
                ": ",
                renderValue InFlowCollection v
              ]
          | (k, v) <- KM.toList o
          ],
        "}"
      ]

-- | Render a string plainly, without quotes, when YAML would read it back as
-- the same string, and as a JSON string otherwise, because every JSON string
-- is a valid double-quoted YAML string.
renderString :: Context -> Text -> String
renderString context t =
  let charactersToQuote = case context of
        TopLevel -> ""
        InFlowCollection -> ",[]{}:#"
      readsBackPlainly =
        not (T.null t)
          && not (T.any (`elem` charactersToQuote) t)
          && either (const False) (== String t) (Yaml.decodeEither' (TE.encodeUtf8 t))
   in if readsBackPlainly
        then T.unpack t
        else renderAsJSON (String t)

renderAsJSON :: JSON.Value -> String
renderAsJSON = TL.unpack . encodeToLazyText
