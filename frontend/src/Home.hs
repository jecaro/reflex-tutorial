{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

module Home (home) where

import Control.Monad (forM_)
import Reflex.Dom.Core hiding (Home)
import Route (Route (..))
import qualified Route
import Utils (routeLink')

home :: (DomBuilder t m, Route.Set t m) => m ()
home =
  elAttr "div" ("class" =: "flex flex-col items-center space-y-4") $
    forM_ [succ Home ..] routeLink'
