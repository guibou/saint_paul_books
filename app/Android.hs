{-# OPTIONS -Wall #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

module Android (widget) where

import Api
import Api ()
import ApiXmlXhr
import Books
import Control.Lens ((^.))
import Control.Monad (join, void)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Functor (($>), (<&>))
import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy (toStrict)
import Data.Text.Lazy.Encoding (decodeUtf8)
import Data.Text.Read (decimal)
import Data.Time
import GHC.Generics
import Language.Javascript.JSaddle (liftJSM)
import Language.Javascript.JSaddle.Object
import Reflex.Dom.Core
import Text.XML.Light
import Webstorage (webStorageDyn)
import Data.Map (Map)
import Data.Functor.Identity (Identity(..))
import ApiXmlXhr (PerformIguanaRequests(..))

pattern CapacityPerUser :: Int
pattern CapacityPerUser = 10

pattern LoanMaxDays :: (Eq t, Num t) => t
pattern LoanMaxDays = 28

tshow :: (Show t) => t -> Text
tshow = Text.pack . show

tread :: Text -> Maybe Int
tread t = case decimal t of
  Right (i, "") -> Just i
  _ -> Nothing

data Settings = Settings
  { capacityThreshold :: Int,
    loanDayThreshold :: Int,
    fontSize :: Maybe Int,
    credentials :: [User],
    iguanaProxy :: Text
  }
  deriving (Show, FromJSON, ToJSON, Generic)

defaultSettings :: Settings
defaultSettings =
  Settings
    { capacityThreshold = 8,
      loanDayThreshold = 5,
      fontSize = Nothing,
      credentials = [],
      iguanaProxy = ""
    }

niceAge :: NominalDiffTime -> Text
niceAge (truncate -> age)
  | (age :: Int) < 60 = tshow age <> " secondes ago"
  | age < 3600 = tshow (age `div` 60) <> " minutes ago"
  | age < (3600 * 24) = tshow (age `div` 3600) <> " hours ago"
  | otherwise = tshow (age `div` (3600 * 24)) <> " days ago"

data RenewStatus = Renewing | RenewIdle | RenewError Text
  deriving (Show, Eq)

data RefreshStatus = Refreshing | Idle | RefreshError Text
  deriving (Show, Eq)

isError :: _
isError (RefreshError _) = True
isError _ = False

nerdFontItem :: (DomBuilder t m) => Text -> m ()
nerdFontItem nfClass = elAttr "i" ("class" =: ("nf " <> nfClass)) $ pure ()

data Visibility = BooksVisibility | SettingsVisibility | CardsVisibility
  deriving (Eq, Show)

pattern RefreshThreshold :: (Eq a, Num a) => a
pattern RefreshThreshold = 3600 -- auto refresh after one hour

logWithTime :: (Text -> IO ()) -> Text -> IO ()
logWithTime pushLog message = do
  time <- getCurrentTime
  pushLog (Text.pack (show time) <> message)

headWidget :: (DomBuilder t m) => m ()
headWidget = do
  elAttr "script" ("src" =: "https://cdn.jsdelivr.net/npm/jsbarcode@3.11.0/dist/JsBarcode.all.min.js") $ pure ()
  elAttr "link" ("rel" =: "stylesheet" <> "href" =: "style.css") $ pure ()
  elAttr "link" ("rel" =: "manifest" <> "href" =: "manifest.json") $ pure ()

widget :: _
widget = do
  mainWidgetWithHead headWidget $
    mdo
      pb <- getPostBuild
      now <- liftIO $ getCurrentTime
      tickE <- tickLossyFrom 1 now pb
      currentClockE <- performEvent (liftIO getCurrentTime <$ tickE)
      currentClock <- foldDyn (\now _ -> now) now currentClockE

      (eventLog, pushLog) <- newTriggerEvent
      webStorageSettings <- webStorageDyn "settings" defaultSettings (updated settingsDyn)
      initSetting <- sample $ current webStorageSettings
      credentialsUniqDyn <- holdUniqDyn ((credentials) <$> (settingsDyn))
      performIguanaRequests <- newSessionManager
      let performIguanaRequest = runSingle performIguanaRequests

      settingsDyn <- foldDyn (\f x -> f x) initSetting updateSettings

      updateSettings <- elDynAttr
        "div"
        ( settingsDyn <&> \settings ->
            "style" =: case fontSize settings of
              Nothing -> "font-size: 4vw"
              -- 4vh means that approximately, each letter will take 4% of the viewport
              -- So we can store 25 letters approximately, which is
              -- the number of letters in the header (there are 29 +
              -- 4 icons). Basically, it fits.
              Just pct -> "font-size: " <> tshow (fromIntegral @_ @Double pct / 100 * 4) <> "vw"
        )
        $ mdo
          let globalRefreshingStates = join $ fmap distributeListOverDyn ((map (\(x, _, _) -> x) . Map.elems) <$> allBooks')
          -- Header widget
          headerE <- el "div" $ do
            dyn $ flip fmap allBooks $ \books -> do
              elAttr "div" ("class" =: "header") $ do
                event <- elAttr "div" ("class" =: "menu") $ mdo
                  es <- el "div" $ do
                    elAttr "a" ("href" =: "#books") $ nerdFontItem "nf-cod-book" <* text "Livres"
                    elAttr "a" ("href" =: "#cards") $ nerdFontItem "nf-fa-id_card" <* text "Cartes"
                    elAttr "a" ("href" =: "#settings") $ nerdFontItem "nf-cod-settings_gear" <* text "Settings"
                    refreshE <- do
                      (event, _) <- el' "span" $ do
                        nerdFontItem "nf-md-reload"
                        text "Reload"
                      pure $ domEvent Click event
                    pure
                      refreshE
                  pure es

                case books of
                  [] -> text "No user, add them in the Setting panel"
                  _ -> do
                    elAttr "div" ("id" =: "status") $ do
                      let oldest_update = minimum (map fst books)
                      let status = foldStatus $ concatMap snd books

                      let capacity = length books * CapacityPerUser

                      el "div" $ do
                        text "Capacity: "
                        text $ tshow (due status) <> "/" <> tshow capacity
                        let total_reservation = available status + waiting status
                        if total_reservation > 0
                          then do
                            text "Reservation: "
                            text $ tshow (available status) <> "/" <> tshow total_reservation
                          else
                            pure ()
                      dyn_ $
                        globalRefreshingStates <&> \refreshingState ->
                          if
                            | all (== Idle) refreshingState -> do
                                el "div" $ do
                                  text " Refreshed: "

                                  let niceAgeDyn =
                                        fromUniqDynamic $
                                          uniqDynamic $
                                            ( currentClock <&> \now -> do
                                                let iguanaAge = now `diffUTCTime` oldest_update
                                                niceAge iguanaAge
                                            )

                                  dynText niceAgeDyn
                            | any isError refreshingState -> text $ "Error when refreshing, see logs"
                            | otherwise -> do
                                el "div"
                                  $ elAttr
                                    "progress"
                                    []
                                  $ text
                                    ""
                                let nb_done = length $ filter (== Idle) refreshingState
                                el "div" $ do
                                  text "Refreshing:"
                                  text $ tshow $ nb_done
                                  text " / "
                                  text $ tshow $ length refreshingState
                    elAttr "div" ("id" =: "renewStatus") $ do
                      dyn_ $
                        renewStatus <&> \status -> do
                          case status of
                            RenewIdle -> pure ()
                            Renewing -> do
                              text "Renewing: "
                              elAttr "progress" [] $ text ""
                            RenewError t -> do
                              text t
                          pure ()
                pure event
          refreshnerdFontButtonE <- switchHold never headerE

          let today = fromUniqDynamic $ uniqDynamic $ utctDay <$> currentClock

          -- Listing widget
          let allBooks = join $ fmap distributeListOverDyn $ (map ((\(_, x, _) -> x)) . Map.elems) <$> allBooks'

          -- Update the details for the different book on demand
          --
          -- Here I compute which books need the updated details
          let updateBookDetailsE :: Event _ (Map Text Book)  = attach (current bookDetailsDyn) (updated allBooks) <&> \(details :: Map Text (Maybe Text), books) -> do
                   let booksWithBarcode = Map.fromList $ do
                                 book <- concat $ map snd books
                                 pure (book.barcode, book)
                   let bookToUpdate = booksWithBarcode `Map.difference` details
                   bookToUpdate

          eFetchedBatch <- getBookDetails performIguanaRequests updateBookDetailsE

          -- And there it is a nightmare to sync with webstorage
          bookDetailsDyn <- webStorageDyn ("details") mempty (updated bookDetailsDynRunning)
          detailsStart <- sample (current bookDetailsDyn)
          bookDetailsDynRunning <- foldDyn (<>) detailsStart eFetchedBatch

          let chevalBooks = join $ fmap distributeListOverDyn $ (fmap (\(a, b, c) -> (,,) <$> a <*> b <*> c) . Map.elems) <$> allBooks'
          let chevalBooks1 = concatMap (\(rs, (t, books), user) -> (rs,t,user,) <$> books) <$> chevalBooks

          allBooks' <- elAttr "div" ("id" =: "cards") $ listWithKey (fmap (Map.fromList . map (\u -> (login (credential u), u))) credentialsUniqDyn) $ \login userDyn -> mdo
            webStorageBooks <- webStorageDyn ("book" <> login) (now, []) (updated booksDyn)
            initBooks <- sample $ current webStorageBooks
            booksDyn <-
              foldDyn
                (\new _old -> new)
                initBooks
                (leftmost [updateBooks, renewBook])

            let renewBook = attachWithMaybe f (current booksDyn) renewRes
                f (t, books) renewedBookM = do
                  case renewedBookM of
                    Left _ -> Nothing
                    Right (newBook) -> do
                      let bookMap = Map.fromList $ do
                            b <- books
                            pure (barcode b, b)

                      -- This is ugly... I'm on the logic for one user, but the
                      -- event is for multiple users, so I'm checking that the
                      -- refreshed book is part of the list of known books for
                      -- this user...
                      case Map.lookup (barcode newBook) bookMap of
                        Nothing -> Nothing
                        Just _ -> do
                          let newMap = Map.insert (barcode newBook) newBook bookMap
                          Just (t, Map.elems newMap)

            let latestRefresh = fst <$> booksDyn
            let shouldAutoRefresh =
                  attachWith
                    ( \(latestRefresth, status) now ->
                        now `diffUTCTime` latestRefresth > RefreshThreshold && status /= Refreshing
                    )
                    ((,) <$> current latestRefresh <*> current refreshStatus)
                    (updated currentClock)
            let autoRefreshEvent = ffilter (\v -> v) $ shouldAutoRefresh

            let refreshEvent =
                  leftmost
                    [ updated userDyn,
                      tag (current userDyn) refreshnerdFontButtonE,
                      tag (current userDyn) autoRefreshEvent
                    ]
            (fanEither -> (updateError, updateBooks)) <- refreshBook (logWithTime pushLog) performIguanaRequest refreshEvent

            refreshStatus <-
              foldDyn (\new _old -> new) Idle $
                leftmost
                  [ updateBooks
                      $> Idle,
                    RefreshError
                      <$> updateError,
                    refreshEvent
                      $> Refreshing
                  ]

            el "details" $ do
              el "summary" $ do
                dynText (displayName <$> userDyn)
                text " "

                dyn_ $
                  refreshStatus <&> \status -> do
                    dyn_ $
                      booksDyn <&> \(_, books) -> do
                        let status = foldStatus books
                        text $ tshow $ due status
                        text $ " / " <> tshow CapacityPerUser
                        text " "
                        let total_reservation = available status + waiting status
                        if total_reservation > 0
                          then do
                            text "Reservation: "
                            text $ tshow (available status) <> "/" <> tshow total_reservation
                          else
                            pure ()
                    case status of
                      Refreshing -> do
                        el "progress" $ text ""
                      RefreshError t -> text t
                      Idle ->
                        pure ()
              el "div" $ do
                -- I don't really understand, but if there is no delay, the
                -- barcode is not displayed correctly.
                -- I will investigate later, but for now, it works simply.
                b <- getPostBuild
                b' <- delay 1 b
                barcodeWidget b' login

              booksDyn <- elAttr "table" ("class" =: "books") $ do
                -- TODO: the complete block is rebuilt if anything changes, but
                -- that's fine. Maybe later we could introduce finer grained
                -- updates, for example, based on barcode
                void $ simpleList (snd <$> booksDyn) $ \bookDyn ->
                  dyn $
                    ((,) <$> bookDyn <*> userDyn) <&> \(book, user) ->
                      displayBook bookDetailsDyn user book today
                pure $ booksDyn

              pure (refreshStatus, booksDyn, userDyn)

          -- Settings
          --
          updateSettings <- elAttr "div" ("id" =: "settings") $ do
            updateSettings <- settingsPanel settingsDyn
            el "details" $ do
              el "summary" $ text "logs"
              -- Keep only the latest 100 lines of log
              logDyn <- foldDyn (\x l -> take 100 $ x : l) [] eventLog
              el "pre" $ dynText (Text.unlines <$> logDyn)
            pure updateSettings

          -- Book details
          renewE' <- elAttr "div" ("class" =: "details" <> "id" =: "details") $ do
            dyn $
              currentBookM <&> \case
                Nothing -> pure never
                Just (book, user) -> do
                  elAttr "img" ("src" =: cover book) $ pure ()
                  pb <- getPostBuild
                  displayBookDetails performIguanaRequests (pb $> book)
                  el "div" $ text $ "author:" <> author book
                  el "div" $ text $ "full title:" <> fullTitle book
                  el "div" $ text $ "link_id:" <> book.link
                  el "pre" $ text $ toStrict $ decodeUtf8 $ encodePretty book.originalPayload

                  renewE <- button "Renew"
                  pure (renewE $> (book, user))
          renewE <- switchHold never renewE'

          renewStatus <-
            foldDyn (\new _old -> new) RenewIdle $
              leftmost
                [ renewE
                    $> Renewing,
                  renewRes <&> \case
                    Left t -> RenewError t
                    Right _ -> RenewIdle
                ]

          renewRes <- renewBook pushLog performIguanaRequest renewE

          performEvent_ $
            renewRes
              <&> ( \resM -> liftIO $ do
                      case resM of
                        Left err -> pushLog (tshow err)
                        Right _ -> pure ()
                  )
          pure ()

          res <- elAttr "table" ("class" =: "books" <> "id" =: "books") $ do
            listViewWithKey ((Map.fromList . zip [0 :: Int ..] . sortOn (status . (\(_, _, _, x) -> x))) <$> chevalBooks1) $ \_idx d -> do
              e <- dyn ((\(_, _, user, book) -> displayBook bookDetailsDyn user book today) <$> d)
              switchHold never e

          currentBookM <-
            foldDyn
              ( \new _old -> case Map.toList new of
                  [(_, x)] -> Just x
                  _ -> Nothing
              )
              Nothing
              res

          pure updateSettings
      pure ()

displayBook :: _ => Dynamic t (Map Text (Maybe Text)) -> User -> Book -> Dynamic t Day -> m _
displayBook bookDetailsDyn user book today = do
  el "tr" $ do
    selectedBook <- el "td" $ mdo
      (e, _) <- elAttr' "a" ("href" =: ("#details")) $ nerdFontItem "nf-fa-image"

      pure (domEvent Click e $> (book, user))

    el "td" $ do
      -- Take the first letter of the username as "short" name
      text $ Text.take 1 (displayName user)
    case status book of
      DueAt dueDate -> do
        let remainingDays = diffDays dueDate <$> today
        let colorClass remainingDays
              | remainingDays > LoanMaxDays `div` 2 = "" :: Text
              | remainingDays > 3 = "late-ok"
              | otherwise = "late-critical"
        elDynAttr "td" (("class" =:) . colorClass <$> remainingDays) $ dynText $ ((\remainingDays -> tshow remainingDays <> "d") <$> remainingDays)
      Waiting -> do
        el "td" $ text "W"
      Available -> do
        el "td" $ text "A"
    el "td" $ mdo
      (e, _) <- elDynAttr' "div" (set <&> \b -> if b then Map.singleton "style" "text-decoration-line: line-through" else []) $ do
        let bookSerieTome = bookDetailsDyn <&> \m ->
                case Map.lookup book.barcode m of
                  Just (Just t) -> do
                    let (prefix, suffix) = Text.breakOnEnd "," t
                    (Just $ Text.strip (Text.dropEnd 1 prefix), case decimal (Text.strip suffix) of
                            Right (i, "") -> Just i
                            _ -> Nothing)
                  _ -> (book.serie, book.tome)
        dyn_
          ( bookSerieTome <&> \x -> do
              case x of
                (Nothing, Nothing) -> pure ()
                (Just serie, Nothing) -> do
                  elAttr "span" ("class" =: "serie") $ do
                    text serie
                (Just serie, Just tome) -> do
                  elAttr "span" ("class" =: "serie") $ do
                    text serie
                    text ", "
                    text (tshow tome)
                (Nothing, Just tome) -> do
                  elAttr "span" ("class" =: "serie") $ do
                    text (tshow tome)
              elAttr "span" ("class" =: "title") $ do
                text book.title
              case book.shelfmark of
                Nothing -> pure ()
                Just shelfmark -> elClass "span" "shelfmark" $ do text shelfmark
          )
      let click = domEvent Click e
      set <- foldDyn (\_ v -> not v) False click
      pure ()
    pure selectedBook

settingsPanel :: (DomBuilder t m, MonadSample t m, PostBuild t m, MonadFix m, MonadHold t m) => Dynamic t Settings -> m (Event t (Settings -> Settings))
settingsPanel settingsDyn = do
  el "table" $ do
    Settings {..} <- sample $ current settingsDyn
    fontSizeDyn <- el "tr" $ do
      el "td" $ text "Font size (%)"
      el "td" $ do
        inputNumber (fromMaybe 100 fontSize)
    capacityThresholdDyn <- el "tr" $ do
      el "td" $ text "Total capacity threshold"
      el "td" $ do
        inputNumber capacityThreshold

    loanDayThresholdDyn <- el "tr" $ do
      el "td" $ text "Loan day threshold"
      el "td" $ inputNumber loanDayThreshold

    credentialsDyn <- el "details" $ do
      el "summary" $ text "Credentials"
      credValue <-
        value
          <$> textAreaElement
            ( def
                & textAreaElementConfig_initialValue
                .~ (toStrict $ decodeUtf8 $ encodePretty credentials)
                & textAreaElementConfig_elementConfig
                . elementConfig_initialAttributes
                .~ []
            )
      el "div" $
        dyn_ $
          credValue <&> \t -> case eitherDecodeStrict @[User] (encodeUtf8 t) of
            Right _ -> text ""
            Left e -> text $ "Error: " <> Text.pack e
      pure credValue

    pure $
      leftmost
        [ (\v -> \settings -> settings {capacityThreshold = v}) <$> updated capacityThresholdDyn,
          ((\v settings -> settings {loanDayThreshold = v}) <$> updated loanDayThresholdDyn),
          ((\v settings -> settings {fontSize = Just v}) <$> updated fontSizeDyn),
          ( ( \v settings -> case decodeStrict (encodeUtf8 v) of
                Nothing -> settings
                Just credentials' -> settings {credentials = credentials'}
            )
              <$> updated credentialsDyn
          )
        ]

inputNumber :: (DomBuilder t m, MonadHold t m, MonadFix m) => Int -> m (Dynamic t Int)
inputNumber defaultValue = mdo
  elem <-
    inputElement
      ( def
          & inputElementConfig_initialValue
          .~ tshow defaultValue
          & inputElementConfig_elementConfig
          . elementConfig_initialAttributes
          .~ [("type", "number")]
          & inputElementConfig_elementConfig
          . elementConfig_modifyAttributes
          .~ (e <&> \v -> [("type", Just "number"), ("style", if v then Nothing else Just "border-color: red")])
      )

  let e = (updated $ value elem) <&> \v -> isJust (tread v)

  foldDyn
    ( \t old -> case tread t of
        Nothing -> old
        Just new -> new
    )
    defaultValue
    (updated $ value elem)

-- | Display a barcode code128 on a event
barcodeWidget :: (_) => _ -> _ -> m ()
barcodeWidget event value = do
  elAttr "div" ("class" =: "barcode-parent") $ do
    elAttr
      "canvas"
      ( "class" =: "barcode"
          <> "jsbarcode-format" =: "code128"
          <> "jsbarcode-value" =: value
          <> "jsbarcode-textmargin" =: "0"
          <> "jsbarcode-fontoptions" =: "bold"
          <> "jsbarcode-height" =: "40"
      )
      $ pure ()

    let foo = liftJSM $ do
          v <- jsg1 ("JsBarcode" :: String) (".barcode" :: String)
          _ <- v ^. js0 ("init" :: String)

          pure ()
    performEvent_ (event $> foo)

displayBookDetails :: _ => _ -> Event t Book -> m ()
displayBookDetails performIguanaRequests bookE = do
  eDetails <- getBookDetails performIguanaRequests (Identity <$> bookE)
  detailsDyn <- holdDyn Nothing (runIdentity <$> eDetails)
  dyn_ $
    ( detailsDyn
        <&> ( \t -> case t of
                Nothing -> pure ()
                Just t -> el "pre" (text t)
            )
    )

getBookDetails :: _ => PerformIguanaRequests t m -> Event t (f Book) -> m (Event t (f (Maybe Text)))
getBookDetails performIguanaRequests bookE = do
  eDetails <- bookDetails (\_t -> pure ()) performIguanaRequests bookE
  pure $
    ( fmap (\case
        Just t -> do
          case parseXMLDoc t of
            Nothing -> Nothing
            Just root -> serie
              where
                serie = Text.pack . expandMetadata <$> case (mapMaybe getFullTitleData (findElements (unqual "Element") root)) of
                    (x:_) -> Just $ x
                    _ -> Nothing

                expandMetadata :: String -> String
                expandMetadata [] = []
                expandMetadata s@(x:xs)
                  | "#!#" `isPrefixOf` s =
                      case Text.breakOn "#!#" (Text.pack $ drop 3 s) of
                        (meta, rest) -> extractDisplay (Text.unpack meta) ++ expandMetadata (Text.unpack rest)
                  | otherwise = x : expandMetadata xs
                  where
                    -- Takes the last segment after '^' (e.g., "Uindex04^demon^Demon" -> "Demon")
                    extractDisplay :: String -> String
                    extractDisplay = reverse . takeWhile (/= '^') . reverse
                getFullTitleData el = do
                  labelEl <- findChild (unqual "Label") el
                  if strContent labelEl == "FullSeries"
                    then strContent <$> findChild (unqual "Data") el
                    else Nothing
        Nothing -> Nothing
    ))
      <$> eDetails
