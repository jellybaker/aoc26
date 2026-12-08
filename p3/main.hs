main :: IO ()
main = do
  contents <- readFile "input_3.txt"
  let input = lines contents
  print input 


