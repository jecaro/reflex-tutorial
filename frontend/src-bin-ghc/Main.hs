{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Frontend
import qualified Language.Javascript.JSaddle.WebSockets as JSaddle
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Application.Static as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Network.WebSockets as WebSocket
import Reflex.Dom.Core
import qualified Route

main :: IO ()
main = do
  app <-
    JSaddle.jsaddleOr
      WebSocket.defaultConnectionOptions
      (mainWidgetWithHead Frontend.head $ Route.run Frontend.body)
      fallback
  putStrLn "serving app on http://localhost:3000"
  Warp.run 3000 app
  where
    static :: Wai.Application
    static = Wai.staticApp $ Wai.defaultFileServerSettings "static/out"

    fallback :: Wai.Application
    fallback request respond = case Wai.pathInfo request of
      ("css" : _) -> static request respond
      ("js" : _) -> static request respond
      ["jsaddle.js"] -> JSaddle.jsaddleApp request respond
      -- any other path is a route of the app
      _ -> respond $ Wai.responseLBS HTTP.status200 [("Content-Type", "text/html")] index

    -- lib.js is loaded before the app starts so that it can be called right away
    index :: LBS.ByteString
    index =
      LBS.unlines
        [ "<!DOCTYPE html>",
          "<html>",
          "<head></head>",
          "<body>",
          "<script src='/js/lib.js'></script>",
          "<script src='/jsaddle.js'></script>",
          "</body>",
          "</html>"
        ]
