{-# OPTIONS_GHC -Wall #-}
module Yermolovych09 where

data Rose a = Node a (Forest a) deriving  (Show, Eq)
type Forest a = [Rose a]

root :: Rose a -> a
root (Node x _) = x

children :: Rose a -> Forest a
children (Node _ cs) = cs

strictDescFrom :: Int -> [Int] -> Bool
strictDescFrom k xs = xs == [k-1, k-2 .. 0]

-- Задача 1 -----------------------------------------			   
rank :: Rose a -> Int
rank (Node _ cs) = length cs

-- Задача 2-----------------------------------------
isBinomTree :: Ord a => Rose a -> Bool
isBinomTree (Node x cs) =
  let k      = length cs
      degs   = map rank cs
      heapOk = all ((x <=) . root) cs && all isBinomTree cs
      structOk = strictDescFrom k degs
  in heapOk && structOk

-- Задача 3 -----------------------------------------
isBinomHeap :: Ord a => Forest a -> Bool
isBinomHeap []       = True
isBinomHeap [t]      = isBinomTree t
isBinomHeap (t:u:hs) = isBinomTree t && rank t < rank u && isBinomHeap (u:hs)

-- Задача 4 -----------------------------------------
combineTrees :: Ord a => Rose a -> Rose a -> Rose a
combineTrees ta tb
  | rank ta /= rank tb = error "combineTrees: ranks differ"
  | root ta <= root tb = Node (root ta) (tb : children ta)
  | otherwise          = Node (root tb) (ta : children tb)

-- Задача 5 -----------------------------------------
extractMin :: Ord a => Forest a -> a
extractMin []     = error "extractMin: empty heap"
extractMin (t:ts) = foldl min (root t) (map root ts)

insertTree :: Ord a => Rose a -> Forest a -> Forest a
insertTree t [] = [t]
insertTree t (u:us)
  | rank t < rank u  = t : u : us
  | rank t > rank u  = u : insertTree t us
  | otherwise        = insertTree (combineTrees t u) us

-- Задача 6-----------------------------------------
mergeHeaps :: Ord a => Forest a -> Forest a -> Forest a
mergeHeaps h []     = h
mergeHeaps h (t:ts) = mergeHeaps (insertTree t h) ts

-- Задача 7-----------------------------------------
insert :: Ord a => a -> Forest a -> Forest a
insert x = insertTree (Node x [])

removeMinTree :: Ord a => Forest a -> (Rose a, Forest a)
removeMinTree []     = error "removeMinTree: empty heap"
removeMinTree [t]    = (t, [])
removeMinTree (t:ts) =
  let (t', ts') = removeMinTree ts
  in if root t <= root t' then (t, ts) else (t', t:ts')

-- Задача 8-----------------------------------------
deleteMin :: Ord a => Forest a -> Forest a
deleteMin [] = error "deleteMin: empty heap"
deleteMin ts =
  let (tMin, rest) = removeMinTree ts
      newHeap = reverse (children tMin)
  in mergeHeaps rest newHeap

-- Задача 9-----------------------------------------
binomSort :: Ord a => [a] -> [a]
binomSort xs = go (foldl (flip insert) [] xs)
  where
    go [] = []
    go h  = let m = extractMin h in m : go (deleteMin h)

-- Задача 10 -----------------------------------------
toBinary :: Forest a -> [Int]
toBinary [] = []
toBinary hs =
  let rs = map rank hs
      rmax = maximum rs
  in [ if i `elem` rs then 1 else 0 | i <- [rmax, rmax-1 .. 0] ]

-----------------------------------------------------  
-- Приклади деяких дерев...

t1, t2, t3, t4, t5, t6, t7, t8 :: Rose Int
--  Зауваження: t7 - результат злиття t5 і t6

-- t1 .. t4 з'являються на Мал. 1...
t1 = Node 4  []
t2 = Node 1 [Node 5 []]
t3 = Node 2 [Node 8 [Node 9 []], 
             Node 7 []]
t4 = Node 2 [Node 3 [Node 6 [Node 8 []], 
                     Node 10 []],
             Node 8 [Node 9 []],
             Node 7 []]

-- t5 і t6 зліва на Мал.2; t7 - справа на Мал.2
t5 = Node 4 [Node 6 [Node 8 []], 
                     Node 10 []]
t6 = Node 2 [Node 8 [Node 9 []], Node 7 []]
t7 = Node 2 [Node 4 [Node 6 [Node 8 []], Node 10 []],
             Node 8 [Node 9 []], 
             Node 7 []]

-- Додаткове дерево...
t8 = Node 12 [Node 16 []]

------------------------------------------------------
-- Приклади деяких куп...

h1, h2, h3, h4, h5, h6, h7 :: Forest Int
-- Two arbitrary heaps for testing...
h1 = [t2, t7]
h2 = [Node 1 [Node 12 [Node 16 []],
              Node 5 []],
      Node 2 [Node 4 [Node 6 [Node 8 []],
                      Node 10 []],
              Node 8 [Node 9 []],
              Node 7 []]]

-- h3 показана на Мал.3...
h3 = [t1, t2, t4]

-- Дві додаткові купи використовуються далі. Вони зліва на Мал.4(a)...

h4 = [t2, t5]
h5 = [t1, t8]

-- h6 - результат злиття h4 і h5, справа на Мал.4(b)...
h6 = [Node 4 [],
      Node 1 [Node 4 [Node 6  [Node 8 []],
                      Node 10 []],
              Node 12 [Node 16 []],
              Node 5 []]]

-- h7 показана на Мал.5...
h7 = [Node 4 [Node 4 [Node 12 [Node 16 []],
                      Node 5 []],
              Node 6 [Node 8 []],
              Node 10 []]]