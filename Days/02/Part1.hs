import Control.Monad (forM_)
import Data.IORef (newIORef, readIORef, writeIORef)

main :: IO ()
main = do
  contents <- readFile "input.txt"
  let prog = concat (words contents)
      list = cycle (f ["roygbv"]) -- Infinite repeating track

  -- Robot starts at index 0 ('r'), so the first valid step is index 1
  printCombinations prog list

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
