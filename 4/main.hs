import Data.List 

instructions barcode = c 1
  where
    c n
      | all same . rotate . chop n $ barcode = n
      | otherwise = c (n + 1)

rotate [] = []
rotate ks
  | null heads = []
  | otherwise  = heads : rotate tails
  where
    (heads, tails) = foldr step ([], []) ks
    step []     acc    = acc
    step (a:as) (h, t) = (a : h, as : t)

same xs = (length . filter (/='?') . nub $ xs) <= 1

chop n w
  | length w <= n = [w ++ (take (n - length w) . cycle $ "?")]
  | otherwise     = x : chop n xs
  where
    (x,xs) = splitAt n w

main = do
  input <- readFile "input"
  return $ instructions . concat . words $ input
