import Data.Map (Map, fromListWith, toList)
import Data.List (sortOn)

getCounts :: [Int] -> Map Int Int
getCounts = fromListWith (+) . map (,1)

parse :: String -> [Int] 
parse = map read . lines

day1 :: String -> Int
day1 = product . map fst . take 3 
      . reverse 
      . sortOn  snd 
      . toList 
      . getCounts 
      . parse 

day2 :: String -> Int
day2 = product . map fst . take 3 . sortOn snd . toList . getCounts . parse

main :: IO ()
main = do
  contents <- readFile "day1/input.txt"
  print $ day2 contents