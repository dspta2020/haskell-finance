{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Vector as V

import MakeMasterList ( makeMasterList, Transaction(..), masterFilteredFilePath)
import Data.Time ( toGregorian )
import Data.List ( groupBy )
import Data.Csv ( decodeByName, Name, encodeByName )
import Data.Vector ( Vector, fromList )
import System.FilePath ((</>))

sameMonth :: Transaction -> Transaction -> Bool 
sameMonth t1 t2 = m1 == m2 
  where
    (_, m1, _) = toGregorian . date $ t1
    (_, m2, _) = toGregorian . date $ t2

parseRows :: BL.ByteString -> Either String (Vector Transaction)
parseRows = fmap snd . decodeByName

pathToCleanDataDir :: FilePath
pathToCleanDataDir = "." </> "cleaned-data"

writeGroupFiles :: [Transaction] -> IO ()
writeGroupFiles t = BL.writeFile fp $ encodeByName headers t
  where 
    fp = pathToCleanDataDir </> (take 7 . show . date . (!! 0) $ t) ++ ".csv"
    headers :: Vector Name
    headers = fromList ["Date", "Description", "Debit", "Credit"]

main :: IO ()
main = do 

  putStrLn "\nRunning Main!"

  -- OPTIONAL: get the most recent updated master list
  _ <- makeMasterList

  -- get the raw bytes from from the master CSV
  rawBytes <- BS.readFile masterFilteredFilePath

  -- bind the parsing result here
  let parseResult = parseRows . BL.fromStrict $ rawBytes
  
  -- if the case was an error print the error and die
  -- otherwise get the results for further processing
  lst <- case parseResult of 
    Left err -> error $ "Error: " ++ err
    Right vec -> pure (V.toList $ vec)

  -- get the transactions grouped by month and write them to files
  mapM_ writeGroupFiles . groupBy sameMonth $ lst

  putStrLn "\nDone with Main!"
