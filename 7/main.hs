import qualified Data.Map.Strict as M
import Data.List
import Data.Char

data Point = Point (Int, Int)
  deriving (Show, Eq)

instance Num Point where
  Point (x,y) + Point (a,b) = Point (x+a, y+b)
  Point (x,y) - Point (a,b) = Point (x-a, y-b)
  Point (x,y) * Point (a,b) = Point (x*a, y*b)

  negate (Point (x,y)) = Point (-x, -y)
  abs (Point (x,y)) = Point (abs x, abs y)
  signum (Point (x,y)) = Point (signum x, signum y)
  fromInteger n = Point (fromInteger n, fromInteger n)

(./) :: Point -> Int -> Point
Point (x,y) ./ n = Point (x `div` n, y `div` n)

between :: Point -> Point -> Point
between a b = (a + b) ./ 2

data Location = Between String String | At Point | From Point String
  deriving (Show, Eq)

wordsWhen :: (Char -> Bool) -> String -> [String]
wordsWhen p s =  case dropWhile p s of
  "" -> []
  s' -> w : wordsWhen p s''
    where (w, s'') = break p s'

convertLocation l
  | c == "at" = (a, At . p . last $ l)
  | c == "between" = (a, Between (l!!3) (l!!5))
  | otherwise = (a, From (p (l!!2)) (last l))
  where
    c = l!!2
    a = (head l)

findShovel m = fs "SHOVEL"
  where
    fs str = case M.lookup str m of
      Just (At a) -> a
      Just (Between a b) -> between (fs a) (fs b)
      Just (From p a) -> fs a + p
      Nothing -> Point (-1,-1)

findAll locs = step (M.fromList ats) betweens froms
  where
    ats      = [(a,p) | (a, At p)       <- locs]
    betweens = [l | l@(_, Between _ _) <- locs]
    froms    = [l | l@(_, From _ _)    <- locs]

step known [] [] = known
step known bets frs
  | null bets' && null frs' = new
  | known == new = error ("GAHHHHHH\n"
     ++ "Known: " ++ show new ++ "\n"
     ++ "Betweens: " ++ show bets' ++ "\n"
     ++ "Froms: " ++ show frs')
  | otherwise = step new bets' frs'
  where
    (k, frs') = filterFroms known [] frs
    (new, bets') = filterBetweens k [] bets

filterFroms k frs' [] = (k, frs')
filterFroms k frs' (l@(a, From offset b):xs) =
  case (M.lookup a k, M.lookup b k) of
    (Just pa, Just pb) -> filterFroms k frs' xs
    (Just pa, Nothing) -> filterFroms (M.insert b (pa - offset) k) frs' xs
    (Nothing, Just pb) -> filterFroms (M.insert a (pb + offset) k) frs' xs
    _ -> filterFroms k (l:frs') xs

filterBetweens k bets' [] = (k, bets')
filterBetweens k bets' (l@(a, Between b c):xs) =
  case (M.lookup a k, M.lookup b k, M.lookup c k) of
    (Just pa, Just pb, Just pc) -> filterBetweens k bets' xs
    (Nothing, Just pb, Just pc) -> filterBetweens (M.insert a (between pb pc) k) bets' xs
    (Just pa, Nothing, Just pc) -> filterBetweens (M.insert b (2 * pa - pc) k) bets' xs
    (Just pa, Just pb, Nothing) -> filterBetweens (M.insert c (2 * pa - pb) k) bets' xs
    _ -> filterBetweens k (l:bets') xs

p :: String -> Point
p = Point . (\(a,b) -> (read a, read (tail b))) . break (==',') . filter (/='+')

-- oh god it's linear equations

-- representa em I pra n ter trabalho
generateEquations = unlines . map f
  where
    v a = "p_" ++ a
    c (x,y) = "(" ++ show x ++ "+(" ++ show y ++ ")*I)"

    f (a, At (Point p)) = v a ++ "-" ++ c p
    f (a, From (Point p) b) = v a ++ "-" ++ v b ++ "-" ++ c p
    f (a, Between x y) = "2*" ++ v a ++ "-" ++ v x ++ "-" ++ v y

main = do
  input <- readFile "input"
  let locs = map (convertLocation . words) . wordsWhen (=='\n') . map toLower $ input
  writeFile "temp" (generateEquations locs)
