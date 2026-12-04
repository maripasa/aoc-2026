import Data.List

instructions :: String -> Int
instructions barcode
  | a == ["?"] = 1
  | otherwise = i c
  where
    a = map (:[]) . nub $ barcode
    c = comb (filter (/="?") a) []
    i (p:ps)
      | same barcode (cycle p) = length p
      | otherwise = i ps

same :: String -> String -> Bool
same [] i = True
same (b:bs) (i:is)
  | b == '?'  = same bs is
  | otherwise = b == i && same bs is

comb :: [String] -> [String] -> [String]
comb w [] = w ++ comb w w
comb w ws = n ++ comb w n
  where 
    n = [r ++ rs | r<-w , rs<-ws]

main = do
  input <- readFile "input"
  return $ sum . map instructions . concat . words $ input
