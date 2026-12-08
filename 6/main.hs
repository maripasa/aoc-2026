import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.List

wordsWhen :: (Char -> Bool) -> String -> [String]
wordsWhen p s = 
  case dropWhile p s of
    "" -> []
    s' -> w : wordsWhen p s''
      where (w, s'') = break p s'

neighboorhood :: [[Int]] -> M.Map Int (S.Set Int)
neighboorhood = nb M.empty
  where
    nb m [] = m
    nb m ((k:cs):xs) = nb (M.insertWith S.union k (S.fromList cs) nm) xs
      where
        nm = foldr (\c m -> M.insertWith S.union c (S.singleton k) m) m cs

nb k n = case M.lookup k n of
  Just a -> a
  Nothing -> S.empty

gc m = case find (\(_,nb) -> nn 2 nb) (M.toList m) of
  Just (a,_) -> a
  Nothing -> -1

side m = a : f a (head . S.toList $ nb a m)
  where
    a = gc m
    f p k
      | nn 2 (nb k m) = [k]
      | otherwise = k : f k (head . filter (\x -> x /= p && not (nn 4 (nb x m))) . S.toList $ nb k m)

mesh m = go S.empty (side m)
  where
    go prev row
      | all S.null next = [row]
      | otherwise = row : go (S.fromList row) (map (head . S.toList) next)
      where
        seen = S.union prev (S.fromList row)
        next = map (\x -> S.difference (nb x m) seen) row

transformations m = take 4 (iterate rot m) ++ take 4 (iterate rot (transpose m))
  where rot = map reverse . transpose

findK k m = head [(x,y) | (y,row) <- zip [0..] m, (x,n) <- zip [0..] row, n == k]

pos xy m = lookup xy [((x,y),n) | (y,row) <- zip [0..] m, (x,n) <- zip [0..] row]

nn n x = S.size x == n

find2026 m = answer . head . filter f . transformations . mesh $ m
  where
    (dx2,dy2) = (29-47,59-30)
    (dx3,dy3) = (56-47,35-30)
    f g = pos (x1+dx2,y1+dy2) g == Just 2
       && pos (x1+dx3,y1+dy3) g == Just 3
      where (x1,y1) = findK 1 g
    answer g = (x2026 + 47 - x1, y2026 + 30 - y1)
      where
        (x2026,y2026) = findK 2026 g
        (x1,y1) = findK 1 g

p :: String -> [[Int]]
p i = map (map read . wordsWhen (\a -> a == '-' || a == ',' )) . words $ i

mid n = (\l -> l!!((length l) `div` 2)) . a st S.empty $ [st]
  where
    st = gc n
    a k p d = b k (S.difference (nb k n) p) d
    b k c d
      | nn 2 (nb k' n) = k':d
      | otherwise    = a k' c (k':d)
      where
        k' = head . S.toList . S.delete k
          . (\[n1,n2] -> S.intersection n1 n2)
          . map (\x -> nb x n)
          . S.toList $ c

main = do
  input <- readFile "input"
  print (result input)
  where
    result input = (mid m, find2026 m)
      where m = neighboorhood . p $ input
