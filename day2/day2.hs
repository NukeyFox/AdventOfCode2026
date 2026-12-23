
color 'r' = 0
color 'o' = 1
color 'y' = 2
color 'g' = 3
color 'b' = 4
color 'v' = 5

step n m = if m > n then m - n else step n (m+6)

part1 :: String -> Int
part1 = sum . fst . foldl (\(acc, prev) x -> (step prev x : acc, x)) ([],0) . map color

main :: IO ()
main = do
  contents <- readFile "day2/input.txt"
  print $ part1 contents