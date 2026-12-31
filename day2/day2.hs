
color 'r' = 0
color 'o' = 1
color 'y' = 2
color 'g' = 3
color 'b' = 4
color 'v' = 5

step n m = if m > n then m - n else step n (m+6)

part1 :: String -> Int
part1 = sum . fst . foldl (\(acc, prev) x -> (step prev x : acc, x)) ([],0) . map color

count 'r' [r,o,y,g,b,v] = [r+1,o,y,g,b,v]
count 'o' [r,o,y,g,b,v] = [r,o+1,y,g,b,v]
count 'y' [r,o,y,g,b,v] = [r,o,y+1,g,b,v]
count 'g' [r,o,y,g,b,v] = [r,o,y,g+1,b,v]
count 'b' [r,o,y,g,b,v] = [r,o,y,g,b+1,v]
count 'v' [r,o,y,g,b,v] = [r,o,y,g,b,v+1]
distance [r,o,y,g,b,v] = (r+o+y+g+b+v-5)*6 + 25

part2 :: String -> Int
part2 = distance . foldl (flip count) [0,0,0,0,0,0]


main :: IO ()
main = do
  contents <- readFile "day2/input.txt"
  print $ part2 contents