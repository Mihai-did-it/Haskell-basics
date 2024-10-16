{- | CSE 114A: Intro to Haskell Assignment.
     Do not change the skeleton code!

     You may only replace the `error "TBD:..."` parts.

     For this assignment, you may use any library function on integers
     but only the following library functions on lists:

     length
     (++)
     (==)

 -}

module Hw1 where

import Prelude  hiding (replicate, sum, reverse)


-- | Reverse the order of elements in a list; in other words,
--   `listReverse [x1, x2, ..., xn]` returns `[xn, ..., x2, x1]`.
--
-- >>> listReverse [1,2,3,4]
-- [4,3,2,1]
--
-- >>> listReverse ["i", "want", "to", "ride", "my", "bicycle"]
-- ["bicycle", "my", "ride", "to", "want", "i"]
--
-- >>> listReverse []
-- []


------
------ 
------


listReverse :: [a] -> [a]
listReverse xxs = 
  let res = revHelp xxs []   
  in res ++ []

revHelp :: [a] -> [a] -> [a]
revHelp [] acc = acc
revHelp (y:ys) acc =
  let new_acc = y : acc ++ []
  in revHelp ys new_acc



------
------
------

-- | Determine whether a string is a palindrome (i.e. spelled the same
--   both backwards and forwards).
--
-- >>> palindrome "malayalam"
-- True
--
-- >>> palindrome "palindrome"
-- False
--
-- >>> palindrome ""
-- True

 

------
------
------


palindrome :: String -> Bool
palindrome word = 
  let reversedWord = listReverse word
  in if word == reversedWord ++ "" 
        then True 
        else if reversedWord == word then True else False






------
------
------



-- | `digitsOfInt n` should return `[]` if `n` is not positive,
--    and otherwise returns the list of digits of `n` in the
--    order in which they appear in `n`.
--
-- >>> digitsOfInt 3124
-- [3, 1, 2, 4]
--
-- >>> digitsOfInt 352663
-- [3, 5, 2, 6, 6, 3]
--
-- >>> digitsOfInt -42
-- []


------
------
------


digitsOfInt :: Integer -> [Integer]
digitsOfInt n = 
  if n <= 0 
    then [] ++ [] 
    else 
      let res = build n 
      in res

build :: Integer -> [Integer]
build x = 
  if x == 0 
    then [] 
    else 
      let next = build (x `div` 10)
          last_digit = x `mod` 10
          result = next ++ [last_digit] ++ []
      in result




------
------
------




-- | `digitsOfInts xs` should return a list containing all of the digits
--   for every number in `xs`, in the same order they appeared in `xs`.
--
-- >>> digitsOfInts [3124, 52, -42, 8]
-- [3, 1, 2, 4, 5, 2, 8]
--
-- >>> digitsOfInts []
-- []


------
------
------


digitsOfInts :: [Integer] -> [Integer]
digitsOfInts [] = []
digitsOfInts (num : rest) = 
  let first_digits = digitsOfInt num
      other_digits = digitsOfInts rest
      combined = first_digits ++ other_digits
  in combined

------
------
------


-- | Doubles every other integer in a list,
--   starting with the second element from the right.
--
-- >>> doubleEveryOther [8,7,6,5]
-- [16,7,12,5]
--
-- >>> doubleEveryOther [1,2,3]
-- [2,2,6]
--
-- >>> doubleEveryOther []
-- []


------
------
------

doubleEveryOther :: [Integer] -> [Integer]
doubleEveryOther nums = 
  let doubled = makeDoubles nums 0 []
  in doubled

makeDoubles :: [Integer] -> Int -> [Integer] -> [Integer]
makeDoubles [] _ acc = acc
makeDoubles (n : rest) idx acc = 
  let new_acc = if idx `mod` 2 == 0 
                  then acc ++ [n] 
                  else acc ++ [2 * n]
      new_idx = idx + 1
  in makeDoubles rest new_idx new_acc




------
------
------


-- | Sum the elements of a list
--
-- >>> sumList [1, 2, 3, 4]
-- 10
--
-- >>> sumList [1, -2, 3, 5]
-- 7
--
-- >>> sumList [1, 3, 5, 7, 9, 11]
-- 36

------
------
------

sumList :: [Integer] -> Integer
sumList nums = 
  let result = sumHelper nums 0 
  in result

sumHelper :: [Integer] -> Integer -> Integer
sumHelper [] total = total
sumHelper (n : rest) total = 
  let new_total = total + n
  in sumHelper rest new_total




------
------
------
------
------
------


-- | Validate a credit card number
--
-- >>> validateCardNumber 4012888888881881
-- True
--
-- >>> validateCardNumber 4012888888881882
-- False


------
------
------




validateCardNumber :: Integer -> Bool
validateCardNumber numb =
  if numb < 10 
    then False
    else
      let sum_total = process numb 0 0
      in if sum_total `mod` 10 == 0 
           then True 
           else False


process :: Integer -> Int -> Integer -> Integer
process numb indx s =
  if numb == 0 
    then s
    else
      let remain = numb `div` 10
          dig = numb `mod` 10
          newdig = 
            if indx `mod` 2 == 1 
              then double dig
              else dig
          new_sum = s + newdig  
          new_index = indx + 1  
      in process remain new_index new_sum  


double :: Integer -> Integer
double d =
  let x = d * 2   
  in if x > 9  
       then 
         let first_digit = x `div` 10
             second_digit = x `mod` 10
             summed_digits = first_digit + second_digit
         in summed_digits
       else x 



------
------
------
