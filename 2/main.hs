road = cycle "roygbv"

task1 :: String -> Int
task1 input = fst (foldl step (0, road) input)

task2 :: String -> Int
task2 = error "todo"

step :: (Int, String) -> Char -> (Int, String)
step (currDist, road) next = (totalDist, rest)
  where
    (dist, rest) = distToNext next road
    totalDist = currDist + dist

distToNext :: Char -> String -> (Int, String)
distToNext c s = (dist, rest)
  where
    (taken, rest) = break (== c) s
    dist = case length taken of
      0 -> 6
      n -> n

main :: IO ()
main = do
  content <- readFile "input.txt"
  print "task1"
  print (task1 content)