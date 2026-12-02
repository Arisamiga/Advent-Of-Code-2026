import Control.Monad (forM_)
import Data.IORef (newIORef, readIORef, writeIORef)

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let rawProg = concat (words contents)
      -- Reorder instructions by grouping each color in reverse cycle order
      part2Prog = concatMap (\c -> filter (== c) rawProg) "rvbgyo"
      list = cycle (f ["roygbv"])

  printCombinations part2Prog list

f :: [String] -> [String]
f = concatMap (map (: []))

printCombinations :: String -> [String] -> IO ()
printCombinations word wordsList = do
  steps <- newIORef (0 :: Int)
  startIndex <- newIORef (1 :: Int)

  forM_ word $ \letter -> do
    start <- readIORef startIndex
    found <- newIORef False

    forM_ [start .. start + 5] $ \listIndex -> do
      alreadyFound <- readIORef found
      if alreadyFound
        then pure ()
        else do
          let candidate = wordsList !! listIndex
          if [letter] == candidate
            then do
              writeIORef found True
              writeIORef startIndex (listIndex + 1)
              currentSteps <- readIORef steps
              writeIORef steps (currentSteps + listIndex - start + 1)
            else pure ()
    
  totalSteps <- readIORef steps
  print totalSteps
