--viável só com -O2, mas viável!
--TODO: Usar combinações de diagonais
g g' (x,y) = g' !! x !! y

n (mx,my) (x,y)
  | x >= (mx - 1) = (0, y+1)
  | otherwise     = (x+1, y)

squares g' f = s (0,0) 1
  where
  m@(mx, my) = (length g', length (g'!!0))

  s p@(x,y) l
    | y >= my = 0
    | x + l >= mx || y + l >= my = s (n m p) 1
    | otherwise = f g' p l + s p (l+1)

cls g' (x,y) l rs = length
  [ ()
  | r <- rs, all (=='#') . map (g g') $ [(x+r,y), (x+l,y+r), (x+l-r,y+l), (x,y+l-r)]]

c g' p l = cls g' p l [0]

r g' p@(x,y) l = cls g' p l [0..l-1]

main = do
  input <- readFile "input"
  print ((squares (words input) c), squares (words input) r)
