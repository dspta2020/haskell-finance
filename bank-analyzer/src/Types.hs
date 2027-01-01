{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}

-- src/Types.hs
module Types
  ( Transaction(..)
  , Description(..)
  , USD(..)
  , parseUsd
  , parseDate
  ) where

import DebugRenderable (DebugRenderable(..))

import Data.Time ( Day, parseTimeM, defaultTimeLocale )
import Data.Text ( Text, unpack )
import Data.Foldable ( asum )

-----------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------
-- | All of these kinda go together with the Transaction ADT
data Transaction = Transaction
  { date   :: Day
  , desc   :: Description
  , debit  :: USD
  , credit :: USD
  } deriving (Show, Eq, Ord)

instance DebugRenderable Transaction where
  renderDebug :: Transaction -> String
  renderDebug (Transaction a b c d) = 
    show a ++ " | " ++ renderDebug b ++ " | " ++ renderDebug c ++ " | " ++ renderDebug d
-----------------------------------------------------------------------------------------------------------
-- | Data type for the description field of the Transaction type.. is useful to handle debug formatting
newtype Description = Description
  {
    description :: Text
  } deriving (Show, Eq, Ord)

instance DebugRenderable Description where
  renderDebug :: Description -> String
  renderDebug (Description d)  = getOutputText d'
    where
      -- helper for formatting description field
      maxDescriptionLength = 50
      descriptionColumnWidth = maxDescriptionLength + 3
      d' = unpack d -- unpack once
      -- helper for formatting output string
      getOutputText s
        | length s > maxDescriptionLength = take maxDescriptionLength s ++ "..."
        | otherwise = s ++ replicate (descriptionColumnWidth - length s) ' '
-----------------------------------------------------------------------------------------------------------
-- | Data type for the US dollars -- stores the amount in cents, and then converts back to dollar amounts 
-- when rending the debug. TODO: put comma delimiters for thousands of dollars
newtype USD = USD
  {
    totalCents :: Integer
  } deriving (Show, Eq, Ord)

instance DebugRenderable USD where
  renderDebug :: USD -> String
  renderDebug (USD total)
    | total == 0 = ""
    | otherwise = sign ++ show wholeDollars ++ "." ++ centsText
    where
      (wholeDollars, centsPart) = abs total `divMod` 100
      sign = if total < 0 then "-" else ""
      centsText = if centsPart < 10 then '0' : show centsPart else show centsPart 
-----------------------------------------------------------------------------------------------------------
-- parse the date: `asum` returns first successful parse or Nothing if all fail
-- parseTimeM is the date parser, see description for details on formats
parseDate :: Text -> Maybe Day
parseDate text = asum [parseTimeM True defaultTimeLocale fmt input | fmt <- dateFmts]
  where 
    dateFmts = ["%-m-%-d-%Y", "%-m/%-d/%Y", "%Y-%m-%d"]
    input = unpack text -- unpack once here 

-- in the CSV may be empty fields e.g. if the transaction is a debit, credit may be `""` which will be parsed 
-- into `Nothing` in which case a USD amount of 0 dollars will be default. Note this could be problematic 
-- if there is a malformed field in a row like a extra character (`14a.30` instead of `14.30`) then the result
-- would go straight to USD 0
parseUsd :: Maybe Text -> USD
parseUsd Nothing = USD { totalCents = 0 }
parseUsd (Just val) = USD { totalCents = round $ 100 * ((read . unpack $ val) :: Double) } 
-----------------------------------------------------------------------------------------------------------
