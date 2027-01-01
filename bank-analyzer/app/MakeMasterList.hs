{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}

module MakeMasterList (makeMasterList, Transaction(..), masterFilteredFilePath) where

import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Csv as C

import Data.Text (Text, unpack, toCaseFold )
import Text.Printf ( printf )
import Data.Time ( defaultTimeLocale, parseTimeM, Day, formatTime)
import Data.Foldable ( asum )
import System.Directory ( listDirectory )
import System.FilePath ((</>))
import Data.Vector ( Vector, toList, fromList)
import Data.Csv ( NamedRecord, namedRecord )
import Data.Either ( partitionEithers )
import Data.List ( sortOn, nub, isInfixOf )
import Data.Text.Lazy.Encoding (decodeUtf8)
import Data.Text.Lazy ( toStrict )


------------------------------------------------------------------------------------------------------------
-- | All of these kinda go together with the Transaction ADT
data Transaction = Transaction
  { date   :: Day
  , desc   :: Text
  , debit  :: Maybe Double
  , credit :: Maybe Double
  } deriving (Eq, Ord)

-- Basically outlines the interface from the named record to Transaction
instance C.FromNamedRecord Transaction where
  parseNamedRecord :: NamedRecord -> C.Parser Transaction
  parseNamedRecord m = do
    -- Look up each CSV column and parse its value.
    parsedDate        <- m C..: "Date"
    parsedDescription <- m C..: "Description"
    parsedDebit       <- m C..: "Debit"
    parsedCredit      <- m C..: "Credit"

    day <- maybe (fail "Date is not in a supported format (expected MM-DD-YYYY or MM/DD/YYYY)") pure (parseDate parsedDate)

    -- Build the result after all four values parse successfully.
    pure Transaction
      { date   = day
      , desc   = parsedDescription
      , debit  = parsedDebit
      , credit = parsedCredit
      }

instance C.ToNamedRecord Transaction where
  toNamedRecord :: Transaction -> NamedRecord
  toNamedRecord t = namedRecord 
    [ "Date"        C..= formatTime defaultTimeLocale "%Y-%m-%d" (date t)
    , "Description" C..= desc t
    , "Debit"       C..= debit t
    , "Credit"      C..= credit t
    ]

-- TODO: Clean up this because it could definitely be better
-- cleaned up show for reading the printouts in the vscode terminal window
instance Show Transaction where
  show (Transaction a b c d) = 
    show a ++ " | " ++ printDesc b ++ " | " ++ maybe defaultValue formatAmount c ++ " | " ++ maybe defaultValue formatAmount d
    where
      -- helper for clean dollar formatting
      formatAmount :: Double -> String
      formatAmount v = printf "%5d" intPart ++ decPart 
        where
          intPart = floor v :: Int
          decPart = (drop 1 . printf "%0.2f") $ v - fromIntegral intPart
      
      -- default value if no credit or debit value
      defaultValue = formatAmount 0.0

      -- helper for formatting description field
      maxDescriptionLength = 50
      descriptionColumnWidth = maxDescriptionLength + 3
      printDesc :: Text -> String
      printDesc x
        | length s > maxDescriptionLength = take maxDescriptionLength s ++ "..."
        | otherwise = s ++ replicate (descriptionColumnWidth - length s) ' '
        where
          s = unpack x

-- TODO: Clean this up because I hacked this together not knowing what I'm doing
parseDate :: Text -> Maybe Day
parseDate text =
  -- the case here runs the helper tryFormats which are listed based on whats in the CSVs
  case applyDateParsers text of
    -- date was successfully parsed 
    Just day -> Just day 
    -- all the parsers failed
    Nothing  -> Nothing
  where
  -- applies each parser from the list of date parsers using asum
  -- asum will either return the first Just or if all are Nothing then asum will return 
  -- Nothing
  applyDateParsers :: Text -> Maybe Day
  applyDateParsers input = asum [parser input | parser <- dateParsers]
    where 
    -- here is a list of parsers 
    dateParsers :: [Text -> Maybe Day]
    dateParsers = [parseTimeM True defaultTimeLocale fmt . unpack | fmt <- dateFmts] -- make parsers using list comprehension
      where
        dateFmts :: [String]
        dateFmts = ["%-m-%-d-%Y", "%-m/%-d/%Y", "%Y-%m-%d"] -- %'-'d the dash makes it insensitive to prfixed zeros
------------------------------------------------------------------------------------------------------------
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

-- | Filter transactions where the description does NOT contain any of the provided keywords.
-- The arguments are wrapped in a lambda `f` because `filter` requires a predicate function.
filterByKeywords :: [Transaction] -> [Text] -> [Transaction]
filterByKeywords trs kws = filter f trs
    where
      -- I think this should work because when `isInfixOf` is charged here, it is setting up the target text
      -- which the keywords are searched for in.
      f t = not $ any ((flip isInfixOf) ((unpack . toCaseFold . desc) t)) (map (unpack . toCaseFold) kws)

------------------------------------------------------------------------------------------------------------
-- Some file path constants
masterFilePath :: FilePath
masterFilePath = ("." </> "master-data") </> "masterList.csv"

masterFilteredFilePath :: FilePath
masterFilteredFilePath = ("." </> "master-data") </> "masterListFiltered.csv"

pathToFilterList :: FilePath
pathToFilterList = ("." </> "support-files") </> "ignoredTransactions.txt" 

writeMasterFile :: FilePath -> [Transaction] -> IO ()
writeMasterFile fp tList =
  BL.writeFile fp $ C.encodeByName headers tList
  where 
    headers :: Vector C.Name
    headers = fromList ["Date", "Description", "Debit", "Credit"]
------------------------------------------------------------------------------------------------------------
-- main entrypoint
makeMasterList :: IO ([Transaction])
makeMasterList = do

  putStrLn "\nParsing raw csv files in ./data"

  -- get all the file paths 
  fp <- listDirectory ("." </> "data")
  let allFiles =  map (("." </> "data") </>) fp

  -- read the contents of each file
  rawData <- mapM BL.readFile allFiles

  -- read in Transactions to filter out from support files
  filterTargets <- (map toStrict . map decodeUtf8 . BL.lines) <$> BL.readFile pathToFilterList

  -- do processing here...
  let 
    -- gets byte date into NamedRecords Left is file errors 
    (fileErrors, parsed) = partitionEithers $ map processFile rawData
    -- process NamedRecords into Transactions Left are row errors 
    (rowErrors, goodTrans) = partitionEithers $ (map processRow . concat) parsed
    -- prune the goodly parsed transactions
    masterList = (nub . sortOn date) goodTrans
    -- For debugging without filtering the list
    masterListFiltered = filterByKeywords masterList filterTargets

  putStrLn $ (show $ length allFiles) ++ " files processed:"
  putStrLn $ "\t" ++ (show $ length fileErrors) ++ " file errors" 
  putStrLn $ "\t" ++ (show $ length rowErrors) ++ " row errors" 
  putStrLn $ "\t" ++ (show $ length goodTrans) ++ " total rows processed" 
  putStrLn $ "\t" ++ (show $ length goodTrans) ++ " total rows processed"
  putStrLn $ "\t" ++ (show $ length masterList) ++ " total pruned transactions"
  putStrLn $ "\t" ++ (show $ length masterList - length masterListFiltered) ++ " transactions removed during filtering"
  putStrLn $ "\t" ++ (show $ length masterListFiltered) ++ " transactions retained in Master list after filtering" 

  -- write the results to master csv file
  putStrLn "Writing master csv from pruned Transactions list"
  writeMasterFile masterFilePath masterList

  -- write the results to master csv file
  putStrLn "Writing filtered master from master csv"
  writeMasterFile masterFilteredFilePath masterListFiltered

  putStrLn "MakeMasterList done, returning Master List!\n"
  pure masterList