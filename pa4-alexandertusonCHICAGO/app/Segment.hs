import qualified Data.Map.Strict as M
import qualified Data.Array as A
import Data.Char (isAsciiLower, toLower)
import Data.Maybe (mapMaybe)

type ProbMap = M.Map String Double
maxWordLength :: Int
maxWordLength = 20

-- Parse a line of the frequency file
parseLine :: String -> Maybe (String, Double)
parseLine line =
  case words line of
    (w:e:_) | all isAsciiLower w -> Just (w, read e)
    _ -> Nothing

-- Load frequencies and convert to -log probability
loadFreqs :: FilePath -> IO ProbMap
loadFreqs path = do
  contents <- readFile path
  let pairs = mapMaybe parseLine (lines contents)
      total = sum (map snd pairs)
      probMap = M.fromList [(w, - log (e / total)) | (w,e) <- pairs]
  return probMap

-- Segment a message using DP with negative log probabilities
segmentMessage :: ProbMap -> String -> [String]
segmentMessage probMap text =
  let n = length text
      dp :: A.Array Int (Double, String)
      dp = A.listArray (0,n) $ map go [0..n]

      go 0 = (0, "")
      go i =
        let singleChar = let (costPrev, _) = dp A.! (i-1)
                         in (costPrev + 1000, [text !! (i-1)])
            validWords = [ let (costPrev, _) = dp A.! j
                           in (costPrev + probMap M.! w, w)
                         | j <- [max 0 (i - maxWordLength)..i-1]
                         , let w = take (i-j) (drop j text)
                         , M.member w probMap
                         ]
        in minimum (singleChar : validWords)

      build i
        | i <= 0    = []
        | otherwise = let (_, w) = dp A.! i
                          l = length w
                      in build (i - l) ++ [w]

  in build n

-- Wrap segmented words into lines of at most maxLen characters
wrapWords :: Int -> [String] -> [String]
wrapWords maxLen = go [] 0
  where
    go currentLine _acc [] 
      | null currentLine = []
      | otherwise = [unwords (reverse currentLine)]
    go currentLine acc (w:ws)
      | acc + length w + (if null currentLine then 0 else 1) <= maxLen =
          go (w:currentLine) (acc + length w + if null currentLine then 0 else 1) ws
      | otherwise =
          unwords (reverse currentLine) : go [w] (length w) ws

-- Main program
main :: IO ()
main = do
    -- Load frequency file
    probMap <- loadFreqs "enwiki-2023-04-13.txt"

    -- Read your decoded message
    message <- readFile "ishmael.dec"

    -- Clean message: lowercase letters only
    let messageClean = filter isAsciiLower $ map toLower message

    -- Segment the message
    let segmentedWords = segmentMessage probMap messageClean

    -- Wrap segmented words to 60 characters per line
    let lines60 = wrapWords 60 segmentedWords
    writeFile "ishmael.segmented" (unlines lines60)

    putStrLn "Segmentation complete!"