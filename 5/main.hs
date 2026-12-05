import Data.List
import Numeric
import Data.Char
import qualified Data.Set as S

b4 b i n
  | length (show res) > 4 = n
  | otherwise = res
  where
    res = b i n

bs input = b (map p bs')
  where
    bs' = words . filter (\a -> a /= '[' && a /= ']') $ input
    p "bksp" = (\a -> if length a == 1 then 0 else read . init $ a) . show
    p "oct" = read . octo
    p ('*':num) = (*) (read num)
    p ('/':num) = (\a -> a `div` (read num))
    p x
      | null . filter (=='>') $ x = read . (\a -> a ++ x) . show
      | otherwise = read . map (\a -> if a == head x then last x else a) . show
    b fs' id' = (fs'!!id')

octo n = showIntAtBase 8 intToDigit n ""

comb n w = go n [[x] | x <- w]
  where
    go 0 _   = []
    go 1 acc = acc
    go k acc = acc ++ go (k - 1) [x : xs | x <- w, xs <- acc]

part1 b = sum . nub . map (foldr b 0 ) . comb 3 $ [0..8]

part2 b4 = sum . S.toList . e . S.singleton $ 0
  where
  e s = if s == s' then s else e s'
    where
      s' = foldr S.insert s . concat . map (\a -> map (\b -> b4 b a) [0..8]) . S.toList $ s

main = do
  input <- readFile "input"
  let b = bs input
  print $ (part1 b, part2 (b4 b))

