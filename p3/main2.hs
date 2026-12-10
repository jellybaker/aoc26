import Data.List (elemIndices, elemIndex)
import P1 hiding (main)

coord _ [] = []
coord y (x : xs) = [(y, a) | a <- x] : coord (y+1) xs 

main  :: IO ()
main = do 
  contents <- readFile "input_3.txt"
  let input = lines contents
  let indices = id_hash input
  print (coord 0 indices)
  let points = concat (coord 0 indices)

-- changing r_diff>0 to >= actually one shots it and counts the inline squares too, but I think It's fine to keep just keep rotated squares with this one to have modularity. (I also don't wanna erase my prewritten code)
  let m = [ (a, b, diag, p4) | a <- points, b <- points, let c_diff = snd b - snd a, let r_diff = fst b - fst a, c_diff > 0, r_diff > 0, let p4 = (fst a + c_diff, snd a - r_diff), let diag = (fst a + c_diff + r_diff, snd a - r_diff + c_diff), elem diag points, elem p4 points]
  print m
  print (length m)
  print ((length m) + (n (whole indices)))
