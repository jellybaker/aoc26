import Data.List (elemIndices, elemIndex)
import P1 hiding (main)

coord _ [] = []
coord y (x : xs) = [(a, y) | a <- x] : coord (y+1) xs

main  :: IO ()
main = do 
  contents <- readFile "input_3.txt"
  let input = lines contents
  let indices = id_hash input
  print (coord 0 indices)
