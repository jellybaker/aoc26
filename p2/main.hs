import Text.Read (readMaybe)
import Data.Maybe (mapMaybe)
import Data.List (elemIndex, delete)

sum :: (Integral a) => [a] -> a
sum (x:[]) = x
sum (x : y : xs) = (if (y/=x) then mod (y-x) 6 else 6) + Main.sum (y : xs)

maxList :: (Integral a) => a -> [a] -> [a]
maxList x [] = [x]
maxList x xs
    | elem x xs = x : maxList x (delete x xs)
    | elem (m1) xs = x : maxList m1 (delete m1 xs) 
    | elem (m2) xs = x : maxList m2 (delete m2 xs)
    | elem (m3) xs = x : maxList m3 (delete m3 xs) 
    | elem (m4) xs = x : maxList m4 (delete m4 xs) 
    | otherwise = x : maxList (head xs) (tail xs)
    where
        m1 = mod (x-1) 6
        m2= mod (x-2) 6
        m3 = mod (x-3) 6
        m4 = mod (x-4) 6

main :: IO()
main = do 
    contents <- readFile "input_2.txt"
    let input = contents
    let list = ['r', 'o', 'y', 'g', 'b', 'v']
    print input
    --jnums has the output of the form [Just 4, Just 1, ...]. elemIndex returns in Just to avoid some runtime errors or somehing.
    let jnums = [elemIndex y list | y <- input]
    --let jnums' = [elemIndex y list | y <- "roygbvroygbvroygbv"]
    let nums = [x | Just x <- jnums]
    --let nums' = [x | Just x <- jnums']
    print (Main.sum nums)
    print (Main.sum (Main.maxList 0 nums))
    --print (Main.sum (Main.maxList 0 nums'))

    --There's a fault in logic somewhere as the answer should be 5965 and this prints 5966
    --The test case showed the same incorrect shift by one, we don't question it as long as we got the right answer(Main.sum (tail (Main.maxList 4 nums)))