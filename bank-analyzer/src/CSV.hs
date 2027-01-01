{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}

module CSV 
  ( parseRows
  , writeTransactionsToCsv
  , processFile
  , processRow
  , pathToCleanDataDir
  , masterFilePath
  , masterFilteredFilePath
  , pathToFilterList
  , writeTransactionGroupToCsv
  , printFileErrors
  , printRowErrors
  ) where

import qualified Data.Csv as C
import qualified Data.ByteString.Lazy as BL

import Data.Csv ( NamedRecord, namedRecord, decodeByName)
import Data.Text ( unpack )
import Data.Time ( formatTime, defaultTimeLocale )
import Data.Vector ( Vector, fromList, toList )
import System.FilePath ( (</>) )

import DebugRenderable (DebugRenderable(..))
import Types
    ( Description(description, Description)
    , Transaction(..)
    , parseDate
    , parseUsd
    )

-----------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------
-- These outline the interface going back and forth between Transactions and CSV records. Will just accept
-- the orphaned warning here.

-- | Basically outlines the interface from the `NamedRecord` to `Transaction`
instance C.FromNamedRecord Transaction where
  parseNamedRecord :: NamedRecord -> C.Parser Transaction
  parseNamedRecord m = do
    -- Look up each CSV column and parse its value.
    fileDate          <- m C..: "Date"
    fileDescription   <- m C..: "Description"
    fileDebit         <- m C..: "Debit"
    fileCredit        <- m C..: "Credit"

    -- process the parsed data
    day <- maybe (fail "Date is not in a supported format (expected MM-DD-YYYY or MM/DD/YYYY)") pure (parseDate fileDate)

    -- if Nothing comes back from the parser then a default of USD 0 is used.
    parsedDebit <- pure . parseUsd $ fileDebit
    parsedCredit <- pure . parseUsd $ fileCredit

    -- Build the result after all four values parse successfully.
    pure Transaction
      { date   = day
      , desc   = Description { description = fileDescription }
      , debit  = parsedDebit
      , credit = parsedCredit
      }

instance C.ToNamedRecord Transaction where
  toNamedRecord :: Transaction -> NamedRecord
  toNamedRecord t = namedRecord 
    [ "Date"        C..= formatTime defaultTimeLocale "%Y-%m-%d" (date t)
    , "Description" C..= (unpack . description . desc $ t)
    , "Debit"       C..= (renderDebug $ debit t)
    , "Credit"      C..= (renderDebug $ credit t)
    ]

-----------------------------------------------------------------------------------------------------------
-- CSV related parsing functions

parseRows :: BL.ByteString -> Either String (Vector Transaction)
parseRows = fmap snd . decodeByName

writeTransactionsToCsv :: FilePath -> [Transaction] -> IO ()
writeTransactionsToCsv fp tList =
  BL.writeFile fp $ C.encodeByName headers tList
  where 
    headers :: Vector C.Name
    headers = fromList ["Date", "Description", "Debit", "Credit"]

writeTransactionGroupToCsv :: [Transaction] -> IO ()
writeTransactionGroupToCsv t = writeTransactionsToCsv fp t
  where 
    fp = pathToCleanDataDir </> (take 7 . show . date . (!! 0) $ t) ++ ".csv"

-- | Assume the data in a file has already been read into a byte string then here
-- file level processing occurs trying getting all of the tows into named records. 
-- if a failure happens here its a "file level" failure e.g. there was something 
-- wrong with the csv formatting maybe.
processFile ::BL.ByteString -> Either String ([NamedRecord])
processFile bs =
  -- parse the byte string
  case (C.decodeByName bs) :: Either String (C.Header, (Vector NamedRecord)) of
    -- something went bad collect the error so can be viewed later
    Left err -> Left err
    -- otherwise collect the list of NamedRecords
    Right (_, rows) -> Right $ toList rows

-- | Basically this func is meant for row processing and any failure here
-- should be constrained to a individual row level errors
processRow :: NamedRecord -> Either (String, NamedRecord) Transaction
processRow row = 
  case (C.runParser . C.parseNamedRecord) row of
    Left err -> Left (err, row)
    Right t -> Right t

printFileErrors :: [String] -> IO ()
printFileErrors errs
  | l == 0 = pure () 
  | l > 0 = mapM_ putStrLn ["\t\t" ++ e | e <- errs]
  | otherwise = putStrLn "IDK something bad happened"
  where 
    l = length errs

printRowErrors :: [(String, NamedRecord)] -> IO ()
printRowErrors errs
  | l == 0 = pure () 
  | l > 0 = mapM_ putStrLn ["\t\t" ++ e ++ " ---> " ++ show r | (e, r) <- errs]
  | otherwise = putStrLn "IDK something bad happened"
  where 
    l = length errs

-----------------------------------------------------------------------------------------------------------
-- Hardcoded file paths for now

pathToCleanDataDir :: FilePath
pathToCleanDataDir = "." </> "cleaned-data"

masterFilePath :: FilePath
masterFilePath = ("." </> "master-data") </> "masterList.csv"

masterFilteredFilePath :: FilePath
masterFilteredFilePath = ("." </> "master-data") </> "masterListFiltered.csv"

pathToFilterList :: FilePath
pathToFilterList = ("." </> "support-files") </> "ignoredTransactions.txt" 
-----------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------

