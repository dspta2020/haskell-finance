{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import CSV
  ( writeTransactionGroupToCsv
  )
import Processing 
  ( groupbyMonth
  , makeMasterSheet
  )

------------------------------------------------------------------------------------------------------------
-- main entrypoint
main :: IO ()
main = do 

  putStrLn "\nRunning Main!"

  -- generate the master list here from all of the input CSVs saved in `./data`
  masterList <- makeMasterSheet
  
  -- get the transactions grouped by month and write them to files
  mapM_ writeTransactionGroupToCsv . groupbyMonth $ masterList

  putStrLn "\nDone with Main!"
