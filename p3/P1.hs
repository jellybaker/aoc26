module P1 where

import Data.List (elemIndices, elemIndex )

id_hash :: [String] -> [[Int]]
id_hash [] = []
id_hash (x:xs) = [b | b <- elemIndices '#' x] : id_hash xs

cross_nq :: (Ord a) => [a] -> [a] -> [(a,a)]
cross_nq x y = [(a,b) | a <- x, b <- y, a < b]

diff :: (Int, Int) -> Int
diff (x, y) = y - x

n :: [[(Int, Int)]] -> Int
n [] = 0
n ([] : ys) = n ys
n ((x : xs) : ys)
  | diff x > 0 && diff x <= length ys && elem x (ys !! (diff x - 1)) = 1 + n (xs : ys)
  | otherwise = n (xs : ys)

main :: IO ()
main = do
  contents <- readFile "input_3.txt"
  let input = lines contents
  let indices = id_hash input
  print (indices)
  let whole [] = []
      whole (x : xs) = (cross_nq x x) : whole xs
  
  print (n (whole indices))
