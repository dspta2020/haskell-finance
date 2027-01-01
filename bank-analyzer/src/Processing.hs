{-# LANGUAGE OverloadedStrings #-}

module Processing 
  ( sameMonth
  , filterByKeywords
  , groupbyMonth
  , groupbyYear
  , makeMasterSheet
  ) where

import Types ( Transaction(date, desc) )
import CSV
 ( pathToFilterList
 , processFile
 , processRow
 , printFileErrors
 , printRowErrors
 )

-- wow this is super annoying
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as BS 
import qualified Data.Set as S
import qualified Data.Text as T

import Data.Time ( toGregorian )
import Data.Text ( Text, pack, unpack, toCaseFold )
import Data.List ( isInfixOf, groupBy )  
import System.Directory ( listDirectory )
import Data.Text.Encoding ( decodeUtf8 )
import System.FilePath ( (</> ))
import Data.Either ( partitionEithers )
import Data.List ( sortOn )

-- for temporal grouping of Transactions
sameMonth :: Transaction -> Transaction -> Bool 
sameMonth t1 t2 = m1 == m2 
  where
    (_, m1, _) = toGregorian . date $ t1
    (_, m2, _) = toGregorian . date $ t2

sameYear :: Transaction -> Transaction -> Bool 
sameYear t1 t2 = y1 == y2 
  where
    (y1, _, _) = toGregorian . date $ t1
    (y2, _, _) = toGregorian . date $ t2

groupbyMonth :: [Transaction] -> [[Transaction]]
groupbyMonth = groupBy sameMonth

groupbyYear :: [Transaction] -> [[Transaction]]
groupbyYear = groupBy sameYear

-- | Filter transactions where the description does NOT contain any of the provided keywords.
-- The arguments are wrapped in a lambda `f` because `filter` requires a predicate function.
filterByKeywords :: [Transaction] -> [Text] -> [Transaction]
filterByKeywords trs kws = filter f trs
    where
      -- I think this should work because when `isInfixOf` is "charged" here, it is setting up the target text
      -- which the keywords are searched for in.
      f t = not $ any ((flip isInfixOf) ((unpack . toCaseFold . pack . show . desc) t)) (map (unpack . toCaseFold) kws)

makeMasterSheet :: IO ([Transaction])
makeMasterSheet = do 

  putStrLn "\nParsing raw csv files in ./data"

  -- get all the file paths 
  fp <- listDirectory ("." </> "data")
  let allFiles =  map (("." </> "data") </>) fp

  -- read the contents of each file
  rawData <- mapM BL.readFile allFiles

  -- read in Transactions to filter out from support files
  filterTargets <- (T.lines . decodeUtf8 . BS.toStrict) <$> BL.readFile pathToFilterList

  -- do processing here...
  let 
    -- gets byte date into NamedRecords Left is file errors 
    (fileErrors, parsed) = partitionEithers $ map processFile rawData
    -- process NamedRecords into Transactions Left are row errors 
    (rowErrors, goodTrans) = partitionEithers $ (map processRow . concat) parsed
    -- prune the goodly parsed transactions
    masterList = (sortOn date . S.toList . S.fromList) goodTrans
    -- For debugging without filtering the list
    masterListFiltered = filterByKeywords masterList filterTargets

  putStrLn $ (show $ length allFiles) ++ " files processed:"
  putStrLn $ "\t" ++ (show $ length fileErrors) ++ " file errors"
  printFileErrors fileErrors
  putStrLn $ "\t" ++ (show $ length rowErrors) ++ " row errors" 
  printRowErrors rowErrors
  putStrLn $ "\t" ++ (show $ length goodTrans) ++ " total rows processed" 
  putStrLn $ "\t" ++ (show $ length masterList) ++ " total pruned transactions"
  putStrLn $ "\t" ++ (show $ length masterList - length masterListFiltered) ++ " transactions removed during filtering"
  putStrLn $ "\t" ++ (show $ length masterListFiltered) ++ " transactions retained in Master list after filtering" 

  -- Not going to write files here... Single responsibility will be parsing the input CSVs and generating 
  -- the master spreadsheet

  -- -- write the results to master csv file
  -- putStrLn "Writing master csv from pruned Transactions list"
  -- writeTransactionsToCsv masterFilePath masterList

  -- -- write the results to master csv file
  -- putStrLn "Writing filtered master from master csv"
  -- writeTransactionsToCsv masterFilteredFilePath masterListFiltered

  putStrLn "Done making master list!"
  
  -- return here
  pure masterListFiltered