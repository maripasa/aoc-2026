main = do
  input <- readFile "input"
  let res = id . map (last . words) . lines $ input
  print res
