{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS -Wall #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE RankNTypes #-}

module ApiXmlXhr where

import Api
import ApiRequest
import Books
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.Coerce (coerce)
import Data.Functor (($>), (<&>))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time
import Language.Javascript.JSaddle (MonadJSM)
import Reflex.Dom.Core hiding (link)
import Witherable (Filterable(..))
import Data.Functor.Identity (Identity(..))

-- TODOS
-- - restore the logs
-- - restore the "caching" of the sessionid/credential steps
-- - Cleanup the mess generated during the transition from IO to reflex XHR

refreshBook :: (MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m, Adjustable t m, PostBuild t m, MonadHold t m) => p -> PerformIguanaRequest t m -> Event t User -> m (Event t (Either Text (UTCTime, [Book])))
refreshBook pushLog performIguanaRequest userEvent = do
  refreshBooks pushLog performIguanaRequest userEvent

getAuth :: (MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m, Adjustable t m, PostBuild t m, MonadHold t m) => _ -> PerformIguanaRequest t m -> Event t User -> m (Event t Auth)
getAuth _pushLog performIguanaRequest eUser = do
  let eCredential = fmap credential eUser
  dCredential <- holdDyn (Credential {login = "nologin", password = "nopassword"}) eCredential
  let eLoginTrigger = updated dCredential

  eAuth <-
    fmap switchDyn $
      widgetHold (return never) $
        fmap
          ( \cred -> do
              ePostBuild <- getPostBuild
              getLogin' performIguanaRequest cred ePostBuild
          )
          eLoginTrigger
  pure eAuth

refreshBooks ::
  forall t m.
  (MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m, Adjustable t m, PostBuild t m, MonadHold t m) =>
  _ -> PerformIguanaRequest t m ->
  Event t User ->
  m (Event t (Either Text (UTCTime, [Book])))
refreshBooks pushLog performIguanaRequest eUser = do
  eAuth <- getAuth pushLog performIguanaRequest eUser

  eResult <-
    fmap switchDyn $
      widgetHold (return never) $
        fmap
          ( \auth -> do
              ePostBuild <- getPostBuild
              getLoan' performIguanaRequest auth ePostBuild
          )
          eAuth

  eReservation <-
    fmap switchDyn $
      widgetHold (return never) $
        fmap
          ( \auth -> do
              ePostBuild <- getPostBuild
              getReservation performIguanaRequest auth ePostBuild
          )
          eAuth

  -- Here, I could use performRequests, but I don't really like the API.
  -- Instead, I'll build a dynamic and filter until we get both results
  d1 <- holdDyn Nothing (Just <$> eResult)
  d2 <- holdDyn Nothing (Just <$> eReservation)
  let dCombined = zipDynWith (\xs ys -> (xs, ys)) d1 d2
  let res =
        fmapMaybe id $
          updated $
            dCombined <&> \(e1, e2) -> do
              r <- e1
              r' <- e2
              pure (r <> r')

  eResultWithTime <-
    performEvent
      ( res <&> \items -> do
          curTime <- liftIO getCurrentTime
          pure (curTime, items)
      )

  pure $
    eResultWithTime <&> \(refreshTime, items) ->
      case eitherDecode @[JSONBook] (encode items) of
        Right books -> do
          Right (refreshTime, coerce books)
        Left e -> Left (Text.pack e)

-- | Returns all the book owned by an authenticated user
getLoan' :: (Monad m, MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m) => PerformIguanaRequest t m -> Auth -> Event t x -> m (Event t [Data.Aeson.Value])
getLoan' performIguanaRequest Auth {..} triggerEvent = do
  responseEvent <-
    performIguanaRequest
      ( triggerEvent
          $> \iguanaSession -> iguanaRequest'
            iguanaSession
            "user/loans"
            [ "sessionId" .= session.sessionId,
              -- Note: most of these keys appears in the query I reverse
              -- engineered. I'm too lazy to try to remove some of them.
              "LocationProfile" .= ("" :: Text),
              "range" .= object ["from" .= (1 :: Int), "to" .= (10 :: Int)],
              "sort" .= object ["sortBy" .= ("!" :: Text), "sortDirection" .= ("ASC" :: Text)]
            ]
      )
  pure $
    fmap
      ( \response -> do
          case decodeXhrResponse $ response of
            -- TODO: better error handling
            Nothing -> []
            Just (Response (Items items)) -> items
      )
      responseEvent

getReservation :: (MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m) => PerformIguanaRequest t m -> Auth -> Event t a -> m (Event t [Data.Aeson.Value])
getReservation performIguanaRequest Auth {..} triggerEvent = do
  responseEvent <-
    performIguanaRequest
      ( triggerEvent
          $> \iguanaSession -> iguanaRequest'
            iguanaSession
            "user/reservations"
            [ "sessionId" .= session.sessionId,
              -- Note: most of these keys appears in the query I reverse
              -- engineered. I'm too lazy to try to remove some of them.
              "LocationProfile" .= ("" :: Text),
              "range" .= object ["from" .= (1 :: Int), "to" .= (10 :: Int)],
              "sort" .= object ["sortBy" .= ("!" :: Text), "sortDirection" .= ("ASC" :: Text)]
            ]
      )
  pure $
    fmap
      ( \response -> do
          case decodeXhrResponse $ response of
            -- TODO: better error handling
            Nothing -> []
            Just (Response (Items items)) -> items
      )
      responseEvent

renewBook ::
  (TriggerEvent t m, PerformEvent t m, MonadIO (Performable m), MonadJSM (Performable m), Adjustable t m, PostBuild t m, MonadHold t m, DomBuilder t m, MonadFix m, MonadSample t (Performable m)) =>
  -- | Log mecanism
  (Text -> IO ()) ->
  PerformIguanaRequest t m -> 
  -- | An event with current book and user I want to renew
  Event t (Book, User) ->
  -- | Output book
  m (Event t (Either Text Book))
renewBook pushLog performIguanaRequest eBookUser = do
  dBookUser <- holdDyn (error "not yet") eBookUser
  eAuth <- getAuth pushLog performIguanaRequest (snd <$> eBookUser)

  eResult <-
    fmap switchDyn $
      widgetHold (return never) $
        fmap
          ( \auth -> do
              ePostBuild <- getPostBuild
              bookUser <- sample (current dBookUser)
              let book = fst bookUser
              fmap (book,) <$> refreshLoan performIguanaRequest auth book ePostBuild
          )
          eAuth
  pure $
    eResult <&> \(book, res) -> case res of
      [RenewResponse {success = False, refusalReason}] -> Left refusalReason
      [RenewResponse {success = True, dueDate = newDueDate}] -> Right (let Book {..} = book in Book {status = DueAt newDueDate, ..})
      _ -> (Left "Unknown error, see log")

refreshLoan ::
  (TriggerEvent t m, PerformEvent t m, MonadIO (Performable m), MonadJSM (Performable m), Adjustable t m, PostBuild t m, MonadHold t m) => PerformIguanaRequest t m -> Auth -> Book -> Event t a -> (m (Event t [RenewResponse]))
refreshLoan performIguanaRequest Auth {..} Book {..} triggerEvent = do
  responseEvent <-
    performIguanaRequest
      ( triggerEvent
          $> \iguanaSession -> iguanaRequest'
            iguanaSession
            "user/renewal"
            [ "sessionId" .= session.sessionId,
              "items" .= barcode
            ]
      )

  pure $
    fmap
      ( \response -> do
          case decodeXhrResponse $ response of
            -- TODO: better error handling
            Nothing -> []
            Just (Response (Results val)) -> val
      )
      responseEvent

-- | Log to the library. Returns an 'Auth' which is valid for a few time (not
-- clear how much).
getLogin' :: (Monad m, MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m) => PerformIguanaRequest t m -> Credential -> Event t x -> m (Event t Auth)
getLogin' performIguanaRequest Credential {..} triggerEvent = do
  res <-
    performIguanaRequest
      ( triggerEvent
          $> \iguanaSession -> iguanaRequest'
            iguanaSession
            "user/credentials"
            -- Note: most of these keys appears in the query I reverse
            -- engineered. I'm too lazy to try to remove some of them.
            [ "language" .= ("fre" :: Text),
              "serviceProfile" .= ("Iguana" :: Text),
              "locationProfile" .= ("" :: Text),
              "user" .= login,
              "password" .= password,
              "institution" .= ("" :: Text)
            ]
      )

  pure $
    fmap
      ( \response -> do
          case decodeXhrResponse response of
            Just (Response session) -> Auth {..}
            Nothing -> Auth {session = Session {sessionId = "error", token = "wtf error"}, ..}
      )
      res

iguanaRequest' :: IguanaSession -> Text -> [Pair] -> XhrRequest Text
iguanaRequest' IguanaSession {..} method payload = do
  postJson iguana_proxy $
    object
      [ "payload" .= object ["request" .= object payload],
        "cookies" .= cookies,
        "route" .= (iguana_json_route <> "?sessionId=" <> sessionId <> "&method=" <> method),
        "contentType" .= ("application/json" :: Text)
      ]

iguanaBookDetailsRequest :: IguanaSession -> Book -> XhrRequest Text
iguanaBookDetailsRequest IguanaSession {..} book = do
  let bookId = Text.drop 2 book.link
      payload = "fu=BibSearch&Application=Bib&RequestType=RecordNumber&Database=2&Request=" <> bookId <> "&TemplateId=Iguana_Full&ExportByTemplate=Full&LinkToWord=1&Language=fre&Profile=Iguana&MetaBorrower=ML.X0000215550&ASRProfile=&Versions=1&Namespace=0&SummaryHoldings=ML%2FBDN%2CML%2FGUI%2CML%2FPLC%2CML%2FSGB%2CML%2FMA%2CML%2FME%2CML%2FMC%2CML%2FBSP%2CML%2FBST%2CML%2FNUM&OrigSearchKey=&SessionCMS=&CspSessionId=" <> sessionId <> "&SIDTKN=" <> sessionId
  ( postJson iguana_proxy $
      object
        [ "payload" .= toJSON (payload :: Text),
          "cookies" .= cookies,
          "route" .= iguana_xml_route,
          "contentType" .= ("application/x-www-form-urlencoded" :: Text)
        ]
    )

bookDetails ::
  _ =>
  -- | Log mecanism
  (Text -> IO ()) ->
  PerformIguanaRequests t m ->
  -- | An event with current book I want details about
  Event t (f Book) ->
  -- | Output Details (as xml for now)
  m (Event t (f (Maybe Text)))
bookDetails _pushLog performIguanaRequests eBook = do
  res <- runFunctor performIguanaRequests $ ffor eBook $ \books session ->
    fmap (iguanaBookDetailsRequest session) books
  pure (fmap _xhrResponse_responseText <$> res)

getIguanaSession :: (Monad m, MonadJSM (Performable m), PerformEvent t m, TriggerEvent t m) => Event t b -> m (Event t (Maybe IguanaSession))
getIguanaSession triggerEvent = do
  let request = XhrRequest "GET" iguana_proxy def
  response <- performRequestAsync (request <$ triggerEvent)
  pure $ extractIguanaSession <$> response

extractIguanaSession :: XhrResponse -> Maybe IguanaSession
extractIguanaSession response = do
  decodeXhrResponse $ response

-- | Represents the root of the iguana library, in a cloudfare proxy
--
-- In the future this could be set as an API parameter so it may query other
-- iguana libraries
iguana_proxy :: Text
iguana_proxy = "https://spring-cake-0818.guillaum-bouchard.workers.dev/"

iguana_json_route :: Text
iguana_json_route = "https://mediatheques-saintpaul.re/iguana/Rest.Server.cls"

iguana_xml_route :: Text
iguana_xml_route = "https://mediatheques-saintpaul.re/iguana/Proxy.SearchRequest.cls"

data SessionStatus = NoSession | GettingSession | AvailableSession IguanaSession
  deriving (Show)

newSessionManager ::
  forall m t. _ => 
  m (PerformIguanaRequests t m)
newSessionManager = do
  -- TODO: store in a webstorage
  pb <- getPostBuild
  eMaybeSession <- getIguanaSession pb

  let sessionUpdate = AvailableSession <$> (catMaybes eMaybeSession)

  sessionDyn <- holdDyn NoSession sessionUpdate

  -- TODO: handle the initial query (if possible in a lazy way)
  -- TODO: handle error
  pure $ PerformIguanaRequests $ \event -> do
        performRequestsAsync
          ( attachWithMaybe
              ( \sessionM f -> case sessionM of
                  AvailableSession session -> Just (f session)
                  _ -> Nothing
              )
              (current sessionDyn)
              event
          )

-- | The type of a callback used to enhance a request with the required iguana
-- credentials
type PerformIguanaRequest t m = Event t (IguanaSession -> XhrRequest Text) -> m (Event t XhrResponse)
newtype PerformIguanaRequests t m = PerformIguanaRequests (forall f. Traversable f => Event t (IguanaSession -> f (XhrRequest Text)) -> m (Event t (f XhrResponse)))

runSingle :: _ => PerformIguanaRequests t m -> Event t (IguanaSession -> XhrRequest Text) -> m (Event t XhrResponse)
runSingle (PerformIguanaRequests f) eTrigger = do
  e <- f (fmap (\f -> \session -> Identity $ f session) eTrigger)
  pure (runIdentity <$> e)

runFunctor (PerformIguanaRequests f) eTrigger = do
  f eTrigger
  
