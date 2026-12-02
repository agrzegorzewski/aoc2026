task1 :: [Int] -> Int
task1 xs = product (top3Counts (getCounts xs []))

task2 :: [Int] -> Int
task2 xs = product (bot3Counts (getCounts xs []))

addCount :: Int -> [(Int, Int)] -> [(Int, Int)]
addCount x [] = [(x, 1)]
addCount x ((val, count) : rest)
  | x == val = (val, count + 1) : rest
  | otherwise = (val, count) : addCount x rest

getCounts :: [Int] -> [(Int, Int)] -> [(Int, Int)]
-- getCounts [] acc = acc
-- getCounts (x : xs) acc = getCounts xs (addCount x acc)
getCounts xs acc = foldl (flip addCount) acc xs

qsortCounts :: [(Int, Int)] -> [(Int, Int)]
qsortCounts [] = []
qsortCounts (pivot : rest) = qsortCounts larger ++ [pivot] ++ qsortCounts smaller
  where
    smaller = [x | x <- rest, snd x < snd pivot]
    larger = [x | x <- rest, snd x >= snd pivot]

top3Counts :: [(Int, Int)] -> [Int]
top3Counts xs = [fst x | x <- take 3 (qsortCounts xs)]

bot3Counts :: [(Int, Int)] -> [Int]
bot3Counts xs = [fst x | x <- take 3 (reverse (qsortCounts xs))]

main :: IO ()
main = do
  content <- readFile "input.txt"
  let numbers = map read (lines content)
  print "task1"
  print (task1 numbers)
  print "task2"
  print (task2 numbers)