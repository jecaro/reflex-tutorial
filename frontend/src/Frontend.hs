{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

module Frontend (head, body) where

import Control.Monad.Fix (MonadFix)
import Home (home)
import Javascript (javascript)
import Language.Javascript.JSaddle (MonadJSM)
import LocalStorage (localStorage)
import Reflex.Dom.Core hiding (Home)
import Route (Route (..))
import qualified Route
import TicTacToe (ticTacToe)
import Tutorial1 (tutorial1)
import Tutorial10 (tutorial10)
import Tutorial11 (tutorial11)
import Tutorial2 (tutorial2)
import Tutorial3 (tutorial3)
import Tutorial4 (tutorial4)
import Tutorial5 (tutorial5)
import Tutorial6 (tutorial6)
import Tutorial7 (tutorial7)
import Tutorial8 (tutorial8)
import Tutorial9 (tutorial9)
import Prelude hiding (head)

head :: DomBuilder t m => m ()
head = do
  el "title" $ text "Reflex playground"
  elAttr
    "meta"
    ( "name" =: "viewport"
        <> "content" =: "width=device-width, initial-scale=1.0"
    )
    blank
  elAttr
    "link"
    ( "href" =: "css/styles.css"
        <> "type" =: "text/css"
        <> "rel" =: "stylesheet"
    )
    blank

body ::
  ( DomBuilder t m,
    PostBuild t m,
    MonadHold t m,
    MonadFix m,
    PerformEvent t m,
    MonadJSM m,
    MonadJSM (Performable m),
    Route.Set t m,
    Route.Ask t m
  ) =>
  m ()
body =
  elAttr "div" ("class" =: "mt-4 mb-4 mr-4 ml-4") $
    dyn_ . fmap page =<< Route.ask
  where
    page Home = home
    page Tutorial1 = tutorial1
    page Tutorial2 = tutorial2
    page Tutorial3 = tutorial3
    page Tutorial4 = tutorial4
    page Tutorial5 = tutorial5
    page Tutorial6 = tutorial6
    page Tutorial7 = tutorial7
    page Tutorial8 = tutorial8
    page Tutorial9 = tutorial9
    page Tutorial10 = tutorial10
    page Tutorial11 = tutorial11
    page TicTacToe = ticTacToe
    page Javascript = javascript
    page LocalStorage = localStorage
