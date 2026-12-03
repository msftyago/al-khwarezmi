-- QUIZ: https://adventofcode.com/2026/day/1

-- I messed up this code, lmao


aoc :: [Int] -> Int
aoc inp = aocHelp inp [0, 0] 1

-- return3 :: [Int] -> [Int] -> Int -> [Int]
-- return3 inp mf res
--   | length res == 3 = res
--   | mf !! 1 == 0 || res == 1 = aocHelp inp mf []
--   | otherwise = aocHelp (purge res inp) mf (mf !! 1 : res)

purge :: [Int] -> [Int] -> [Int]
purge [] ground = ground
purge (heretic:targets) ground = purge targets [k | k <- ground, k /= heretic]

-- return3 inp mf [] = aocHelp inp mf []

-- return3 :: [Int] -> [Int] -> [Int] -> [Int] 
-- return3 inp mf finalResult
--   | length finalResult == 1 =
--     aocHelp [f | f <- inp, f /= finalResult !! 0] [0, 0] $ mf !! 0 : finalResult
--   | length finalResult == 2 =
--     aocHelp [f | f <- inp, f /= finalResult !! 0 && f /= finalResult !! 1] [0, 0] $ mf !! 0 : mf !! 1 : finalResult
--   | length finalResult == 3 = reverse mf !! 2 : finalResult
-- return3 inp mf [] = aocHelp inp mf []


aocHelp :: [Int] -> [Int] -> Int -> Int
aocHelp inp mf z
  | length inp == 0 = z
aocHelp (h:t) mf res =
  if mf !! 0 < length [x | x <- t, x == h]
  then aocHelp [f | f <- t, f /= h] [length [x | x <- t, x == h], h] res
  else aocHelp [f | f <- t, f /= h] mf res

-- [X] find the most frequent
-- [ ] pop the found most frequent
-- [ ] do it 3 times
-- [ ] return them in a list
-- [ ] multiply them

-- [ ] find the mf -> to find the second mf use the same list with mf popped


-- ghci> :load some.hs
-- [1 of 2] Compiling Main             ( some.hs, interpreted )
-- Ok, one module loaded.
-- ghci> aoc ll
-- [6,196]
-- ghci> aoc [x | x <- ll, x /= 196]
-- [5,547]
-- ghci> aoc [x | x <- ll, x /= 196 && x /= 547]
-- [5,403]
-- ghci> 196 * 547 * 403
-- 43206436 :)
-- _________________________________________________________________________________________________
