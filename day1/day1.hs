import Data.Map (Map, fromListWith, toList)
import Data.List (sortOn)

getCounts :: [Int] -> Map Int Int
getCounts = fromListWith (+) . map (,1)

parse :: String -> [Int] 
parse = map read . lines

part1 :: String -> Int
part1 = product . map fst . take 3 
      . reverse 
      . sortOn  snd 
      . toList 
      . getCounts 
      . parse 

part2 :: String -> Int
part2 = product . map fst . take 3 . sortOn snd . toList . getCounts . parse

main :: IO ()
main = do
  contents <- readFile "day1/input.txt"
  print $ part1 contents
  print $ part2 contents