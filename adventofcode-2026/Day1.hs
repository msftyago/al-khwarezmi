-- QUIZ: https://adventofcode.com/2026/day/1

-- 1)

aoc :: [Int] -> Int
aoc inp = (foldr (*) 1 [
  (aocHelp inp [0,0] 1)
  ,(aocHelp (purge [aocHelp inp [0, 0] 1] inp) [0,0] 1)
  ,(aocHelp (purge [aocHelp (purge [(aocHelp inp [0, 0] 1)] inp) [0, 0] 1] (purge [aocHelp inp [0, 0] 1] inp)) [0,0] 1)
  ])

purge :: [Int] -> [Int] -> [Int]
purge [] ground = ground
purge (heretic:targets) ground = purge targets [k | k <- ground, k /= heretic]

aocHelp :: [Int] -> [Int] -> Int -> Int
aocHelp inp mf z
  | length inp == 0 = z
aocHelp (h:t) mf res =
  if mf !! 0 < length [x | x <- t, x == h]
  then aocHelp [f | f <- t, f /= h] [length [x | x <- t, x == h], h] h
  else aocHelp [f | f <- t, f /= h] mf res
-- ___________________________________________________________________________________________________

-- 2)
aoc2 :: [Int] -> Int
aoc2 inp = let
  mf = length [x | x <- inp, x == (inp !! 0)]
  in
  (foldr (*) 1 [
  (aocHelp2 inp [mf] 0)
  ,(aocHelp2 (purge [aocHelp2 inp [mf] 0] inp) [mf] 0)
  ,(aocHelp2 (purge [aocHelp2 (purge [(aocHelp2 inp [mf] 0)] inp) [mf] 0] (purge [aocHelp2 inp [mf] 0] inp)) [mf] 0)
  ])
  
aocHelp2 :: [Int] -> [Int] -> Int -> Int
aocHelp2 inp mf z
  | length inp == 0 = z
aocHelp2 (h:t) mf res =
  if mf !! 0 > length [x | x <- t, x == h]
  then aocHelp2 [f | f <- t, f /= h] [length [x | x <- t, x == h], h] h
  else aocHelp2 [f | f <- t, f /= h] mf res
