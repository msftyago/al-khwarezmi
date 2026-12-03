-- QUIZ: https://adventofcode.com/2026/day/2

-- NOTES:
-- [0, 1, 2, 3, 4, 5]
--  r  o  y  g  b  v

-- ______________________________________________________________________

day2 :: String -> Int
day2 inp = hfn (encode inp []) [0..5] 0 0

hfn :: [Int] -> [Int] -> Int -> Int -> Int
hfn (next:inp) order prev res
  | next == prev = hfn inp order prev $ res + 6
  | prev > next = hfn inp order next $ (+) res $ (length $ drop prev order) + (length $ take next order)
  | prev < next = hfn inp order next $ (+) res $ (length $ drop prev $ take next order)
hfn [] order prev res = res

encode :: String -> [Int] -> [Int]
encode (h:t) res = case h of
  'r' -> (encode t (0:res))
  'o' -> (encode t (1:res))
  'y' -> (encode t (2:res))
  'g' -> (encode t (3:res))
  'b' -> (encode t (4:res))
  'v' -> (encode t (5:res))
encode [] res = reverse res
  

-- inpt = "rvgovgoggygrgovoogogoygoryryorgyyrrgoygggrvrrvroggrgyrgvoggrygroggrygovrogorggvvoorrggoggrvgoogrggrvyororroovrgvrgroggoyogggvorggyvrovyrrgrorvygggrgvrrgrgroggvvoggyvvrygrogygyyooyvgggogoggygrorooyogrvrggvrrggorogryorrrggogrrrrvyvrrorrrogoygvggvogorgrrvogygroyrygrvooggrrovvoryvorggvyyyrorrgyoorrorrgvrvoggroorovggrgvgrvrgorryogoygvvgoyrrorgrvgyvogorygyrgoorovorgrrrrroyggrvrggyggorgrorgrogvgrrgyrvvygrgyorororggrvyvyooorgggrrygryvoogygggrrryvoyorvvyrgrvogrgggggggovorgvrroyvgvorrrryggogryyoogvyogyrvrrrooogrvorgyogroyoroogroyvgvygovooggrrrrrovrrorggvrggggggyvyvgggoororoorryrgyrgrrvrygogoyggorgyrvgorrrgorgrggoogyyyvgyoroyyyroyogrrvrrggryryyoygogyygrrvrvgrororogvrgggyyvvoovyoryrgooyvyrooyvvogyvrgrrorovygovyoyovygygoygyvgyrvgryorvgrgyvyoogrryyrvrvgrrvrgogorrooooggroryyrgrvyogorrgyyyroyoooorvrooryvogororovyrgyovyggoorrrvgroororgvrvygrgoryrggyoggoggyroogvygooyoggorgovvvoorogvvrogrygrrvgyggorogryrogrovrgrgogygrvyggvyogrgrgogggygoorggovg" :: String

