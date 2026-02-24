module Main where

import Data.Char (isAsciiLower)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import System.IO

inputFile :: FilePath
inputFile = "enwiki-2023-04-13.txt"

outputFile :: FilePath
outputFile = "entropy.txt"

main :: IO ()
main = do
  contents <- readFile inputFile

  let pairs =
        filter (isValidWord . fst) $
          mapMaybe parseLine $
            lines contents

      entMap = entropyMap pairs

  writeFile outputFile (formatOutput entMap)
  putStrLn "entropy.txt written."

parseLine :: String -> Maybe (String, Int)
parseLine line =
  case words line of
    [w, nstr] -> Just (w, read nstr)
    _ -> Nothing

isValidWord :: String -> Bool
isValidWord = all isAsciiLower

entropyMap :: [(String, Int)] -> M.Map String Double
entropyMap pairs =
  let total = fromIntegral (sum (map snd pairs))
   in M.fromList
        [ (w, -logBase 2 (fromIntegral c / total))
          | (w, c) <- pairs
        ]

formatOutput :: M.Map String Double -> String
formatOutput m =
  unlines
    [ w ++ " " ++ show e
      | (w, e) <- M.toAscList m
    ]
