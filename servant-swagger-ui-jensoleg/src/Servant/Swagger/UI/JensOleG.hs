{-# LANGUAGE ConstraintKinds            #-}
{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE DeriveGeneric              #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE TemplateHaskell            #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE UndecidableInstances       #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Servant.Swagger.UI
-- Copyright   :  (C) 2016-2018 Oleg Grenrus
-- License     :  BSD-3-Clause
-- Maintainer  :  Oleg Grenrus <oleg.grenrus@iki.fi>
--
-- Provides 'SwaggerUI' and corresponding 'jensolegSwaggerSchemaUIServer' to embed
-- <https://github.com/jensoleg/swagger-org Jens-Ole Graulund themed swagger ui> into the application.
--
-- All of the UI files are embedded into the binary.
--
-- /An example:/
--
-- @
-- -- | Actual API.
-- type BasicAPI = Get '[PlainText, JSON] Text
--     :\<|> "cat" :> Capture ":name" CatName :> Get '[JSON] Cat
--
-- -- | API type with bells and whistles, i.e. schema file and swagger-ui.
-- type API = 'SwaggerSchemaUI' "swagger-ui" "swagger.json"
--     :\<|> BasicAPI
--
-- -- | Servant server for an API
-- server :: Server API
-- server = 'jensolegwaggerSchemaUIServer' swaggerDoc
--     :\<|> (pure "Hello World" :\<|> catEndpoint)
--   where
--     catEndpoint name = pure $ Cat name False
-- @

module Servant.Swagger.UI.JensOleG (
    -- * Swagger UI API
    SwaggerSchemaUI,
    SwaggerSchemaUI',
    jensolegSwaggerSchemaUIServer,
    jensolegSwaggerSchemaUIServerWithOAuth,
    jensolegSwaggerSchemaUIServer',
    jensolegSwaggerSchemaUIServerWithOAuth',

    -- ** ReDoc theme
    jensolegIndexTemplate,
    jensolegFiles,
    ) where

import Servant.Swagger.UI.Core

import Data.Aeson      (ToJSON, Value, encode)
import Data.ByteString (ByteString)
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.FileEmbed (embedDir, embedFile)
import qualified Data.List as List
import Data.Text       (Text)
import Data.Text.Encoding (decodeUtf8, decodeUtf8')
import qualified Data.Text as T
import Language.Haskell.TH (runIO)
import Servant

-- | Serve alternative Swagger UI.
--
-- Current version: @79f3bba07b070cfab1d8c245c4f9229052e20a1a@
--
-- See <https://github.com/jensoleg/swagger-ui>
jensolegSwaggerSchemaUIServer
    :: (Server api ~ Handler Value, ToJSON a)
    => a -> Server (SwaggerSchemaUI' dir api)
jensolegSwaggerSchemaUIServer =
    jensolegSwaggerSchemaUIServerWithOAuth Nothing

-- | Serve alternative Swagger UI with optional @initOAuth@ options.
jensolegSwaggerSchemaUIServerWithOAuth
    :: (Server api ~ Handler Value, ToJSON a)
    => Maybe Value -> a -> Server (SwaggerSchemaUI' dir api)
jensolegSwaggerSchemaUIServerWithOAuth oauthOptions =
    swaggerSchemaUIServerImpl (jensolegIndexTemplateWithOAuth oauthOptions) jensolegFiles

-- | Use a custom server to serve the Swagger spec source.
jensolegSwaggerSchemaUIServer'
    :: Server api -> Server (SwaggerSchemaUI' dir api)
jensolegSwaggerSchemaUIServer' =
    jensolegSwaggerSchemaUIServerWithOAuth' Nothing

-- | Use a custom server to serve the Swagger spec source with optional
-- @initOAuth@ options.
jensolegSwaggerSchemaUIServerWithOAuth'
    :: Maybe Value -> Server api -> Server (SwaggerSchemaUI' dir api)
jensolegSwaggerSchemaUIServerWithOAuth' oauthOptions =
    swaggerSchemaUIServerImpl' (jensolegIndexTemplateWithOAuth oauthOptions) jensolegFiles

jensolegIndexTemplate :: Text
jensolegIndexTemplate = $(do
    let path = "jensoleg.index.html.tmpl"
    contents <- runIO (BS.readFile path)
    either (fail . show) (const [| decodeUtf8 $(embedFile path) |]) (decodeUtf8' contents))

jensolegIndexTemplateWithOAuth :: Maybe Value -> Text
jensolegIndexTemplateWithOAuth oauthOptions =
    T.replace "SERVANT_SWAGGER_UI_OAUTH_OPTIONS" encodedOptions jensolegIndexTemplate
  where
    encodedOptions = maybe "null" (escapeInlineScriptJson . decodeUtf8 . LBS.toStrict . encode) oauthOptions

escapeInlineScriptJson :: Text -> Text
escapeInlineScriptJson =
    T.replace "\x2029" "\\u2029"
    . T.replace "\x2028" "\\u2028"
    . T.replace "&" "\\u0026"
    . T.replace ">" "\\u003e"
    . T.replace "<" "\\u003c"

jensolegFiles :: [(FilePath, ByteString)]
jensolegFiles =
    List.sortOn fst . fmap (Bifunctor.first ('/' :)) $ $(embedDir "jensoleg-dist")
