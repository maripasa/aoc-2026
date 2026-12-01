import System.IO
import Data.List

sor res cur [] = (cur:res)
sor res (c, count) (x:xs)
  | x == c -> sor res (c, count + 1) xs
  | otherwise -> sor ((c, count):res) (x, 1) xs

main = do
  input <- readFile "input"
  print $ (\s -> (map (foldr (*) 1) $ [take 3 s, take 3 (reverse s)]))
    . map (\(a, c) -> a)
    . sortBy (\(a, c1) (b, c2) -> compare c2 c1)
    . (\(a1:a1s) -> sor [] (a1, 1) a1s)
    . (sort :: [Int] -> [Int])
    . (map read)
    . words
    $ input

-- there is group that does the job too
