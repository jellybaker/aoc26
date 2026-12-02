import Data.List (nub, sort)
import Text.Read (readMaybe)
import Data.Maybe (mapMaybe)
main :: IO()
main = do
	contents <- readFile "input_1.txt"
	let numbers = lines contents
	let inputLines = map read numbers :: [Int]
	let check = nub inputLines
	let count a xs = length [x | x <- xs, x == a] 
	let tup = [(count x inputLines, x) | x <- check]
	--take 3 (reverse(sort tup)) := tup is the list of tuples :: frequency x num; sort arranges it in ascending and then we reverse it (descending) and take the first 3 elements.
	print (product (map snd (take 3 (reverse(sort tup)))))
	print (product (map snd (take 3 (sort(tup)))))
