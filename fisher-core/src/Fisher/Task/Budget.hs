-- | Compact UI metadata budgets and validators for task titles, descriptions,
-- and tool status summaries.
module Fisher.Task.Budget
  ( maxTitleChars
  , maxShortDescChars
  , maxStatusWords
  , compactTitle
  , compactShortDesc
  , compactToolStatus
  , MetadataViolation (..)
  , validateTaskMetadata
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | Maximum character budget for compact task titles.
maxTitleChars :: Int
maxTitleChars = 24

-- | Maximum character budget for compact short descriptions.
maxShortDescChars :: Int
maxShortDescChars = 56

-- | Maximum word count (< 10 words) for tool status summaries.
maxStatusWords :: Int
maxStatusWords = 9

-- | Normalize whitespace and compact a string to at most @limit@ characters,
-- appending @"..."@ when truncated.
compactChars :: Int -> Text -> Text
compactChars limit raw =
  let norm = T.unwords (T.words raw)
   in if T.length norm <= limit
        then norm
        else
          if limit <= 3
            then T.take limit norm
            else
              let prefix = T.stripEnd (T.take (limit - 3) norm)
               in prefix <> "..."

-- | Compact a task title to at most 'maxTitleChars' (24) characters.
compactTitle :: Text -> Text
compactTitle = compactChars maxTitleChars

-- | Compact a short description to at most 'maxShortDescChars' (56) characters.
compactShortDesc :: Text -> Text
compactShortDesc = compactChars maxShortDescChars

-- | Compact a tool status string to at most 'maxStatusWords' (9) words.
compactToolStatus :: Text -> Text
compactToolStatus raw =
  case T.words raw of
    ws
      | length ws <= maxStatusWords -> T.unwords ws
      | otherwise ->
          let kept = take (maxStatusWords - 1) ws
              lastWord = case drop (maxStatusWords - 1) ws of
                (w : _) -> if "..." `T.isSuffixOf` w then w else w <> "..."
                [] -> "..."
           in T.unwords (kept <> [lastWord])

-- | Violation reported when task metadata exceeds a compact UI budget.
data MetadataViolation
  = TitleTooLong !Int
  | ShortDescTooLong !Int
  | StatusTooManyWords !Int
  deriving (Eq, Show)

-- | Validate a task title, optional short description, and optional status text
-- against the compact UI budgets.
validateTaskMetadata :: Text -> Maybe Text -> Maybe Text -> [MetadataViolation]
validateTaskMetadata title mShortDesc mStatus =
  concat
    [ [TitleTooLong titleLen | let titleLen = T.length title, titleLen > maxTitleChars]
    , [ShortDescTooLong descLen | Just d <- [mShortDesc], let descLen = T.length d, descLen > maxShortDescChars]
    , [StatusTooManyWords wordCount | Just s <- [mStatus], let wordCount = length (T.words s), wordCount > maxStatusWords]
    ]
