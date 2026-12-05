-- [*6] [1->9] [9] [3] [0->4] [oct] [bksp] [/3] [*5]
import Data.List
import Numeric
import Data.Char

button :: Int -> Int -> Int
button 0 = (*) 6
button 1 = read . map (\a -> if a == '1' then '9' else a) . show
button 2 = read . (\a -> a ++ "9") . show
button 3 = read . (\a -> a ++ "3") . show
button 4 = read . map (\a -> if a == '0' then '4' else a) . show
button 5 = read . octo
button 6 = (\a -> if length a == 1 then 0 else read . init $ a) . show
button 7 = (\a -> a `div` 3)
button 8 = (*) 5

octo n = showIntAtBase 8 intToDigit n ""

comb n w = go n [[x] | x <- w]
  where
    go 0 _   = []
    go 1 acc = acc
    go k acc = acc ++ go (k - 1) [x : xs | x <- w, xs <- acc]

sumNumbers = sum . nub . map (foldr button 0 ) . comb 3 $ [0..8]
-- ah velho


