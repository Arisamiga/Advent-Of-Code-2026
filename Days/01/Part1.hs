import System.IO
    ( hClose, hGetContents, openFile, IOMode(ReadMode) ) 
import Control.Monad ()
import Data.List (sortOn)
    

main :: IO ()
main = do  
        let list = []
        handle <- openFile "input.txt" ReadMode
        contents <- hGetContents handle
        let singlewords = words contents
            list =  f singlewords
        
        let ans = take 3 $ (reverse (sortBySecond (counts list)))
        let ans1 = mult (getFirsts ans)
        print ans1
        hClose handle

f :: [String] -> [Int]
f = map read

counts :: Eq a => [a] -> [(a, Int)]
counts [] = []
counts (x:xs) =
    (x, 1 + length (filter (== x) xs)) : counts (filter (/= x) xs)

sortBySecond :: Ord b => [(a, b)] -> [(a, b)]
sortBySecond = sortOn snd

getFirsts :: [(a, Int)] -> [a]
getFirsts = map fst

mult :: Num a => [a] -> a
mult [] = 1
mult(x:xs) = x * mult xs