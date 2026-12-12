{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Client-side routing.
--
-- * 'Set': a widget navigates by calling 'set'. Navigation events bubble up
--   through an 'EventWriterT' and are collected by 'run'.
-- * 'Ask': a widget reads the current route with 'ask', threaded down by a
--   'ReaderT'.
module Route
  ( Route (..),
    title,
    parse,
    render,
    Set (..),
    Ask (..),
    link,
    run,
  )
where

import Control.Lens ((%~))
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, runReaderT)
import qualified Control.Monad.Trans.Reader as Reader
import Data.Foldable (find, traverse_)
import Data.Map (Map)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import JSDOM (currentWindowUnchecked)
import JSDOM.EventM (on)
import JSDOM.Generated.History (pushState)
import JSDOM.Generated.Location (getPathname)
import JSDOM.Generated.Window (getHistory, getLocation)
import JSDOM.Generated.WindowEventHandlers (popState)
import Language.Javascript.JSaddle (JSM, MonadJSM, liftJSM)
import Reflex.Dom.Core hiding (Home, link)

data Route
  = Home
  | Tutorial1
  | Tutorial2
  | Tutorial3
  | Tutorial4
  | Tutorial5
  | Tutorial6
  | Tutorial7
  | Tutorial8
  | Tutorial9
  | Tutorial10
  | Tutorial11
  | TicTacToe
  | Javascript
  | LocalStorage
  deriving stock (Eq, Show, Enum, Bounded)

title :: Route -> Text
title Home = "Home"
title Tutorial1 = "Tutorial 1"
title Tutorial2 = "Tutorial 2"
title Tutorial3 = "Tutorial 3"
title Tutorial4 = "Tutorial 4"
title Tutorial5 = "Tutorial 5"
title Tutorial6 = "Tutorial 6"
title Tutorial7 = "Tutorial 7"
title Tutorial8 = "Tutorial 8"
title Tutorial9 = "Tutorial 9"
title Tutorial10 = "Tutorial 10"
title Tutorial11 = "Tutorial 11"
title TicTacToe = "Tic Tac Toe"
title Javascript = "Javascript"
title LocalStorage = "Local storage"

-- | The path is the title in lower case with dashes, e.g. @/tutorial-1@.
render :: Route -> Text
render Home = "/"
render route = "/" <> T.map spaceToDash (T.toLower $ title route)
  where
    spaceToDash ' ' = '-'
    spaceToDash c = c

-- | Unknown paths fall back to 'Home'.
parse :: Text -> Route
parse path =
  fromMaybe Home $ find ((== normalize path) . normalize . render) [minBound ..]
  where
    normalize = T.dropWhileEnd (== '/')

class (Reflex t, Monad m) => Set t m | m -> t where
  set :: Event t Route -> m ()

class (Reflex t, Monad m) => Ask t m | m -> t where
  ask :: m (Dynamic t Route)

instance (Reflex t, Monad m) => Set t (EventWriterT t [Route] m) where
  set = tellEvent . fmap pure

instance (Reflex t, Monad m) => Ask t (ReaderT (Dynamic t Route) m) where
  ask = Reader.ask

instance (Ask t m) => Ask t (EventWriterT t w m) where
  ask = lift ask

-- | An anchor that navigates to the route without reloading the page.
link ::
  forall t m a.
  (DomBuilder t m, Set t m) =>
  Map AttributeName Text ->
  Route ->
  m a ->
  m a
link attrs route inner = do
  let config =
        (def :: ElementConfig EventResult t (DomBuilderSpace m))
          & elementConfig_initialAttributes .~ ("href" =: render route <> attrs)
          & elementConfig_eventSpec
            %~ addEventSpecFlags
              (Proxy :: Proxy (DomBuilderSpace m))
              Click
              (const preventDefault)
  (anchor, result) <- element "a" config inner
  set $ route <$ domEvent Click anchor
  pure result

-- | Run a routed widget: read the initial URL, follow back/forward
-- navigation and push the routes set by the widget to the browser history.
run ::
  ( TriggerEvent t m,
    MonadHold t m,
    PerformEvent t m,
    MonadJSM m,
    MonadJSM (Performable m)
  ) =>
  EventWriterT t [Route] (ReaderT (Dynamic t Route) m) () ->
  m ()
run widget = do
  initialRoute <- liftJSM currentRoute

  (popRoute, triggerPopRoute) <- newTriggerEvent
  liftJSM $ do
    window <- currentWindowUnchecked
    void . on window popState $ liftIO . triggerPopRoute =<< lift currentRoute

  (navRoute, triggerNavRoute) <- newTriggerEvent
  route <- holdDyn initialRoute $ leftmost [popRoute, navRoute]

  (_, navs) <- flip runReaderT route $ runEventWriterT widget
  performEvent_ . ffor navs . traverse_ $ \nav -> liftJSM $ do
    history <- getHistory =<< currentWindowUnchecked
    pushState history (Nothing :: Maybe Text) ("" :: Text) (Just $ render nav)
    liftIO $ triggerNavRoute nav
  where
    currentRoute :: JSM Route
    currentRoute = parse <$> (getPathname =<< getLocation =<< currentWindowUnchecked)
