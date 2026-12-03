import Text.Read (readMaybe)
import Data.Maybe (mapMaybe)
import Data.List (elemIndex)

sum :: (Integral a) => [a] -> a
sum (x:[]) = x
sum (x : y : xs) = (if (y/=x) then mod (y-x) 6 else 6) + Main.sum (y : xs)

main :: IO()
main = do 
    contents <- readFile "input_2.txt"
    let input = contents
    let list = ['r', 'o', 'y', 'g', 'b', 'v']
    print input
    --jnums has the output of the form [Just 4, Just 1, ...]. elemIndex returns in Just to avoid some runtime errors or somehing.
    let jnums = [elemIndex y list | y <- input]
    let nums = [x | Just x <- jnums]
    print (Main.sum nums)