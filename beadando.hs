module Beadando where

import Data.List

showState a = show a
showMage a = show a
eqMage a b =  a == b
showUnit a = show a
showOneVOne a = show a 


type Name = String
type Health = Integer
type Spell = (Integer -> Integer)
type Army = [Unit]
type EnemyArmy = Army
type Amount = Integer


data State a = Alive a | Dead deriving Eq
instance Show a => Show (State a) where
    show (Alive a) = show a
    show Dead = "Dead"


data Entity = Golem Health | HaskellElemental Health deriving (Show, Eq)
data Mage = Master Name Health Spell

papi = let 
    tunderpor enemyHP
        | enemyHP < 8 = 0
        | even enemyHP = div (enemyHP * 3) 4
        | otherwise = enemyHP - 3
    in Master "Papi" 126 tunderpor
java = Master "Java" 100 (\x ->  x - (mod x 9))
traktor = Master "Traktor" 20 (\x -> div (x + 10) ((mod x 4) + 1))
jani = Master "Jani" 100 (\x -> x - div x 4)
skver = Master "Skver" 100 (\x -> div (x+4) 2)

instance Show Mage where
    show (Master a b c)
        | b < 5 = "Wounded " ++ a
        | otherwise = a

instance Eq Mage where
    (Master a b c) == (Master d e f) = (a == d) && (b == e)


data Unit = M (State Mage) | E (State Entity) deriving Eq

instance Show Unit where
    show (M a) = show a
    show (E b) = show b

---------------------------------------------------------------------------------

formationFix :: Army -> Army
formationFix a = filter (\x -> elet x > 0) a ++ filter (\x -> elet x <= 0) a

------------------------------------------------------

over :: Army -> Bool
over a = null $ filter (\x -> elet x > 0) a

--------------------------------------------------------

potionMaster =
   let plx x
        | x > 85  = x - plx (div x 2)
        | x == 60 = 31
        | x >= 51 = 1 + mod x 30
        | otherwise = x - 7
   in Master "PotionMaster" 170 plx

-----

elet :: Unit -> Health
elet (E (Alive (Golem x))) = x
elet (E (Alive (HaskellElemental x))) = x
elet (M (Alive (Master _ x _))) = x
elet _ = 0

halott :: Unit -> Unit
halott (E as)
    | elet (E as) < 1 = E Dead
halott (M as)
    | elet (M as) < 1 = M Dead
halott as = as

valtozas :: Spell -> Unit -> Unit
valtozas a (E (Alive (Golem x))) = halott (E (Alive (Golem (a x))))
valtozas a (E (Alive (HaskellElemental x))) = halott (E (Alive (HaskellElemental (a x))))
valtozas s (M (Alive (Master nm x sp))) = halott (M (Alive (Master nm (s x) sp)))
valtozas _ (E (Dead)) = (E (Dead))
valtozas _ (M (Dead)) = (M (Dead))

-----

fight :: EnemyArmy -> Army -> Army
fight [] bs = bs
fight as [] = []
fight ((E (Alive (Golem _))):as) (b:bs) = (valtozas (\x -> x - 1) b) : fight as bs
fight ((E (Alive (HaskellElemental _))):as) (b:bs) = (valtozas (\x -> x - 3) b) : fight as bs
fight ((M (Alive (Master _ _ s))):as) (b:bs) = (valtozas s b) : fight as (map (\x -> valtozas s x) bs)
fight ((E (Dead)):as) (b:bs) = b : fight as bs
fight ((M (Dead)):as) (b:bs) = b : fight as bs

-------------------------------------------

haskellBlast :: Army -> Army
haskellBlast [] = []
haskellBlast [x] = [valtozas (\y -> y - 5) x]
haskellBlast fs = (eleje fs) ++ (kozepe fs) ++ (vege fs) where
    eleje :: Army -> Army
    eleje fs = genericTake (hol (sumList fs []) - 1) fs
    kozepe fs = map (valtozas (\y -> y - 5)) (genericTake 5 (genericDrop ((hol $ sumList fs []) - 1) fs))
    vege fs = genericDrop ((hol $ sumList fs []) + 4) fs
            
sumList :: Army -> [Health] -> [Health]
sumList [fs] g = g ++ [pozOrNeg fs]
sumList f@(_:fs) g = sumList fs (g ++ [sum $ map pozOrNeg (take 5 f)])

pozOrNeg :: Unit -> Health
pozOrNeg as
    | elet as <= 0 = 0
    | 5 - elet as < 0 = 5
    | otherwise = elet as

hol :: [Health] -> Health
hol (v:vs) = maxind v vs 1 1 where
    maxind :: Health -> [Health] -> Health -> Health -> Health
    maxind max [a] ind i
        | max < a = i+1
        | otherwise = ind
    maxind max (a:as) ind i
        | max < a = maxind a as (i+1) (i+1)
        | otherwise = maxind max as ind (i+1)

--------------------------------------------------------------------

multiHeal :: Health -> Army -> Army
multiHeal _ [] = []
multiHeal 0 b = b
multiHeal _ b
    | over b = b
multiHeal x c = heal x [] c where
    heal x acc (a:as)
        | elet a <= 0 && as /= [] = heal x (acc ++ [a]) as
        | elet a <= 0 && as == [] = heal x [] (acc ++ [a])
        | as /= [] && x > 0 = heal (x-1) (acc ++ [valtozas (\x -> x + 1) a]) as
        | as == [] && x > 0 = heal (x-1) [] (acc ++ [valtozas (\x -> x + 1) a])
        | otherwise = acc ++ (a:as)

-----------------------------------------------------

battle :: Army -> EnemyArmy -> Maybe Army
battle [] [] = Nothing
battle [] b = Just b
battle a [] = Just a
battle a b
    | over a && over b = Nothing
    | over a = Just b
    | over b = Just a
    | otherwise = battle (formationFix $ multiHeal 20 $ haskellBlast $ fight b a) (formationFix $ fight a b)

-----------------------------------------------------

chain :: Amount -> (Army, EnemyArmy) -> (Army, EnemyArmy)
chain x (a, b) = seged x (a, b) ([], []) where
    seged x ((a:as), (b:bs)) (cc, dd)
        | elet a <= 0 && elet b <= 0 = seged x (as, bs) (cc ++ [a], dd ++ [b])
        | elet a <= 0 && x > 0 = seged (x-1) (as, bs) (cc ++ [a], dd ++ [valtozas (\y -> y - x) b])
        | elet b <= 0 && x > 0 = seged (x-1) (as, bs) (cc ++ [valtozas (\y -> y + x) a], dd ++ [b])
        | x > 1 = seged (x-2) (as, bs) (cc ++ [valtozas (\y -> y + x) a], dd ++ [valtozas (\y -> y - x + 1) b])
        | x == 1 = (cc ++ [valtozas (\y -> y + x) a] ++ as, dd ++ (b:bs))
    seged x ((a:as), []) (cc, dd)
        | x > 0 = (cc ++ [valtozas (\y -> y + x) a] ++ as, dd)
    seged _ (a, b) (cc, dd) = (cc ++ a, dd ++ b)

-----------------------------------------------------

battleWithChain :: Army -> EnemyArmy -> Maybe Army
battleWithChain [] [] = Nothing
battleWithChain [] b = Just b
battleWithChain a [] = Just a
battleWithChain a b
    | over a && over b = Nothing
    | over a = Just b
    | over b = Just a
    | otherwise = battleWithChain (formationFix $ fst $ ch a b) (formationFix $ snd $ ch a b)
    where
        ch a b = (chain 5 ((multiHeal 20 $ haskellBlast $ fight b a), (fight a b)))

------------------------------------------------------

data OneVOne = Winner String | You Health OneVOne | HaskellMage Health OneVOne deriving Eq

instance Show OneVOne where
    show (Winner a) = "<|| Winner " ++ a ++ " ||>"
    show (You a as) = "<You " ++ show a ++ "; " ++ tovabbShow as where
        tovabbShow (You a as) = "You " ++ show a ++ "; " ++ tovabbShow as
        tovabbShow (HaskellMage a as) = "HaskellMage " ++ show a ++ "; " ++ tovabbShow as
        tovabbShow (Winner a) = "|| Winner " ++ a ++ " ||>"
    show (HaskellMage a as) = "<HaskellMage " ++ show a ++ "; " ++ tovabbShow as where
        tovabbShow (You a as) = "You " ++ show a ++ "; " ++ tovabbShow as
        tovabbShow (HaskellMage a as) = "HaskellMage " ++ show a ++ "; " ++ tovabbShow as
        tovabbShow (Winner a) = "|| Winner " ++ a ++ " ||>"

--------------------------------------------------------

finalBattle :: Health -> Health -> OneVOne
finalBattle a b = attack b a 1 where
    attack a b _
        | a <= 0 = HaskellMage 0 (Winner "You")
        | b <= 0 = You 0 (Winner "HaskellMage")
    attack a b 1
        | a < 4 = HaskellMage a (attack (a * 4) (div b 2) 2)
        | b > 20 = HaskellMage a (attack a (b * 3 `div` 4) 2)
        | otherwise = HaskellMage a (attack a (b - 11) 2)
    attack a b 2
        | b < 4 = You b (attack a (b * 4) 1)
        | a > 15 = You b (attack (a * 3 `div` 5) b 1)
        | otherwise = You b (attack (a - 9) b 1)
