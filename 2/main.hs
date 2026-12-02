import Data.List
import Data.Maybe

way = cycle "roygbv"

steps [] path = 0
steps (r:rs) (p1:p2:ps) = 1 + if r == p2 then steps rs (p2:ps) else steps (r:rs) (p2:ps)

maxsteps input path = steps (sortBy key input) path
  where
    key a b = (\[a1, b1] -> compare a1 b1) . map (fromMaybe (-1) . (\x -> elemIndex x "rvbgyo")) $ [a, b]

-- tbm poderia ter usado mod tb, mas pensei instantaneamente em cycle
  -- usando ghci agr tbm
