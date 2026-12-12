{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

module Utils
  ( button',
    buttonClasses,
    inputClasses,
    oneColumnClasses,
    routeLink',
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Reflex.Dom.Core
import Route (Route)
import qualified Route

routeLink' :: (DomBuilder t m, Route.Set t m) => Route -> m ()
routeLink' route =
  Route.link ("class" =: buttonClasses) route
    . text
    $ Route.title route

button' :: DomBuilder t m => Text -> m (Event t ())
button' label = do
  (e, _) <- elAttr' "button" ("class" =: buttonClasses) $ text label
  pure $ domEvent Click e

oneColumnClasses :: Text
oneColumnClasses =
  T.unwords
    [ "flex",
      "flex-col",
      "space-y-4"
    ]

buttonClasses :: Text
buttonClasses =
  T.unwords
    [ "bg-blue-500",
      "hover:bg-blue-600",
      "text-white",
      "px-4",
      "py-2",
      "rounded",
      "text-center"
    ]

inputClasses :: Text
inputClasses =
  T.unwords
    [ "bg-gray-50",
      "border",
      "border-gray-300",
      "rounded-lg",
      "focus:ring-blue-500",
      "focus:border-blue-500",
      "p-2.5"
    ]
