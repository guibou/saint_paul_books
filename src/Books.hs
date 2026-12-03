{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

module Books where

import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Read (decimal)
import Data.Time (Day, defaultTimeLocale)
import Data.Time.Format (parseTimeM)
import GHC.Generics

-- | A book loan
data BookStatus = Available | Waiting | DueAt Day
  deriving (Show, Generic, Eq, ToJSON, FromJSON, Ord)

data Book = Book
  { title :: Text,
    fullTitle :: Text,
    status :: BookStatus,
    author :: Text,
    cover :: Text,
    link :: Text,
    barcode :: Text,
    shelfmark :: Maybe Text,
    originalPayload :: Value,
    tome :: Maybe Int,
    serie :: Maybe Text
  }
  deriving (Show, Generic, Eq, ToJSON, FromJSON)

newtype JSONBook = JSONBook Book

instance FromJSON JSONBook where
  parseJSON value = JSONBook <$> bookFromJSON value

-- | What is actually stored in the book store
data BookStoreStatus = BookStoreStatus
  { -- | Number of rented books
    due :: Int,
    -- | Waiting for reservation
    waiting :: Int,
    -- | Reservation available
    available :: Int
  }
  deriving (Show)

foldStatus :: [Book] -> BookStoreStatus
foldStatus = flip foldl' (BookStoreStatus 0 0 0) $ \acc book ->
  case status book of
    DueAt {} -> acc {due = due acc + 1}
    Waiting -> acc {waiting = waiting acc + 1}
    Available -> acc {available = available acc + 1}

-- | This is used to parse a Book from the iguana json payload
-- The ToJSON / FromJSON instances for Book are used for internal API serialization
bookFromJSON :: Value -> Parser Book
bookFromJSON = withObject "Book" $ \o -> do
  dueDateM <- o .:? "dueDate"
  status <- case dueDateM of
    Just dueDate -> do
      due <- cleanDate dueDate
      pure (DueAt due)
    Nothing -> do
      availableSinceM <- o .:? "availableSince"
      case availableSinceM of
        Nothing -> pure Waiting
        Just (v :: Text) -> do
          pure Available

  author <- o .: "author"
  cover <- cleanImage <$> (o .: "image")
  fullTitle <- o .: "title"
  barcode <- o .: "barcode"
  shelfmark <- o .:? "shelfmark"
  link <- o .: "link"

  let originalPayload = Object o

  let metadata = extractMetadata fullTitle

  pure $ Book {title = metadata.title, tome = metadata.tome, serie = metadata.serie, ..}

cleanDate :: (MonadFail m) => String -> m Day
cleanDate = parseTimeM False defaultTimeLocale "%Y%m%d"

cleanTitle :: Text -> Text
cleanTitle = Text.strip . Text.takeWhile (/= '[')

cleanImage :: Text -> Text
cleanImage t = Text.takeWhile (/= '!') t

data Metadata = Metadata
  { title :: Text,
    serie :: Maybe Text,
    tome :: Maybe Int
  }
  deriving (Show, Eq)

-- | Extract the title, serie name and tome name from the "title" object returned by the server
--
-- See the unit tests for some examples.
extractMetadata :: Text -> Metadata
extractMetadata t = do
  let -- Note: this could be rewritten with regular expression or megaparsec would be dramatically more readable ;)
      -- But I'm unsure there is a regular expression haskell lib compatible with javascript.
      -- The title is of the form:
      -- title_or_serie [something] : title . tome / author ; misc
      --
      -- extract the title or serie
      (title_or_serie, suffix) = Text.span (/= '[') t

      -- skip the something
      (_, Text.drop 1 -> suffix') = Text.span (/= ']') suffix

      -- skip whitespaces
      suffix'' = Text.dropWhile (== ' ') suffix'

      -- Try to parse the title
      (titleM, next) = case Text.uncons suffix'' of
        Just (':', rest) ->
          let (title, rest') = Text.span (\c -> c /= '/' && c /= '.' && c /= ';') rest
           in (Just title, rest')
        _ -> (Nothing, suffix'')
      -- Try to parse the tome
      (tomeM, _author_misc) = case Text.uncons next of
        Just ('.', rest) ->
          let (tome, rest') = Text.span (\c -> c /= '/' && c /= ';') rest
           in (either (const Nothing) (Just . fst) (decimal (Text.dropAround (not . isDigit) tome)), rest')
        _ -> (Nothing, next)

  case titleM of
    Nothing ->
      Metadata
        { title = Text.strip title_or_serie,
          serie = Nothing,
          tome = tomeM
        }
    Just title ->
      Metadata
        { title = Text.strip title,
          serie = Just $ Text.strip title_or_serie,
          tome = tomeM
        }
