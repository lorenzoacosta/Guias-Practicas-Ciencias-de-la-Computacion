import Data.Time (NominalDiffTime)
import Distribution.Compat.NonEmptySet (fromNonEmpty)
import Data.List (union)
import Text.XHtml.Frameset (base)
import Data.List (nub)


sum1:: Num a => [a] -> a
sum1 = foldr(\x rec -> (+) x rec) 0


concatenar:: [a] -> [a] -> [a]
concatenar xs ys = foldr(\x rec -> x: rec) xs ys

--sumasParciales:: Num a => [a] -> [a]
--sumasParciales xs  = foldr(\x rec -> ) [] xs 

permutaciones :: [a] -> [[a]]
permutaciones [] = [[]]
permutaciones xs = concatMap (\i -> insertarEnTodasLasPosiciones (xs !! i) (take i xs ++ drop (i+1) xs)) [0..length xs - 1]

insertarEnTodasLasPosiciones :: a -> [a] -> [[a]]
insertarEnTodasLasPosiciones x ys = [ take i ys ++ [x] ++ drop i ys | i <- [0..length ys] ]

partes:: [a] -> [[a]]
partes = foldr (\x rec -> rec ++  map (x:) rec) [[]]

prefijos:: [a] -> [[a]]
prefijos = foldr (\x rec -> [[]] ++ map (x:) rec ) [[]]

elementosEnPosicionesPares :: [a] -> [a]
elementosEnPosicionesPares [] = []
elementosEnPosicionesPares (x:xs) = if null xs
then [x]
else x : elementosEnPosicionesPares (tail xs)
--no es estructural

entrelazar :: [a] -> [a] -> [a]
entrelazar [] = id
entrelazar (x:xs) = \ys -> if null ys
then x : entrelazar xs []
else x : head ys : entrelazar xs (tail ys)

recr::(a->[a]->b->b)->b->[a]->b
recr f z [] = z
recr f z (x:xs) = f x xs (recr f z xs)

sublistas:: [a] -> [[a]]
sublistas = recr (\x xs rec -> [[]] ++ map (x:) (prefijos xs) ++ rec) [[]]
--anda mal, la lista vacia aparece repetida varias veces, preguntar

sacarUna :: Eq a => a -> [a] -> [a]
sacarUna  = (\e -> recr (\x xs rec -> if e == x then xs else x: rec)[])

insertarOrdenado :: Ord a => a -> [a] -> [a]
insertarOrdenado = (\e -> recr(\x xs rec -> if e <= x then e: x: xs else x: rec) [])

mapPares:: (a -> a -> b) -> [(a,a)] -> [b]
mapPares f = foldr(\(x,y) rec -> f x y : rec) []

mapPares2::(a -> a -> b) -> [(a,a)] -> [b]
mapPares2 f = map(uncurry f)

armarPares:: [a] -> [b] -> [(a,b)]
armarPares xs ys = fst (foldl(\(rec, ys') x -> case ys' of
                                                    (y:ys'') -> (rec ++ [(x,y)], ys'')
                                                    [] -> (rec, []))
                                                    ([], ys) xs)
--zip

mapDoble::(a -> a -> b) -> [a] -> [a] -> [b]
mapDoble f xs ys = foldr(\(x,y) rec -> f x y :rec) [] (armarPares xs ys)
--zipWith

sumaMat::[[Int]] -> [[Int]] -> [[Int]]
sumaMat  = mapDoble (mapDoble (+))

transponer:: [[Int]] -> [[Int]]
transponer m = foldr (\x rec  -> zipWith (:) x rec) (replicate (length (head m)) []) m

data Nat = Zero | Succ Nat

foldNat :: b -> (b -> b) -> Integer -> b
foldNat fZero fSucc n 
    | n <= 0    = fZero
    | otherwise = fSucc (foldNat fZero fSucc (n - 1))



potencia :: Integer -> Integer -> Integer
potencia base = foldNat 1 (* base)

genLista :: a -> (a -> a) -> Integer -> [a]
genLista e f = foldNat [] (\rec -> e : map f rec)

desdeHasta:: Integer -> Integer -> [Integer]
desdeHasta a b = genLista a (+1) (b - a + 1)

data Polinomio a = X | Cte a | Suma (Polinomio a) (Polinomio a)| Prod (Polinomio a) (Polinomio a)

foldPoli:: b -> (a -> b) -> (b -> b -> b) -> (b -> b -> b) -> Polinomio a -> b
foldPoli fX fCte fSuma fProd poli = case poli of
                                        X -> fX
                                        Cte a -> fCte a
                                        Suma i d -> fSuma (rec i) (rec d)
                                        Prod i d -> fProd (rec i) (rec d)
                                        where rec = foldPoli fX fCte fSuma fProd

evaluar :: Num a => a -> Polinomio a -> a
evaluar  x = foldPoli x id (+) (*)

data AB a = Nil | Bin (AB a) a (AB a) deriving Show

foldAB:: b -> (b -> a -> b -> b) -> AB a -> b
foldAB fNil fBin ab = case ab of
                Nil -> fNil
                (Bin i r d) -> fBin (rec i) r (rec d)
                where rec = foldAB fNil fBin


altura:: AB a -> Int
altura = foldAB 0 (\i r d -> 1 + max i d)


ab = Bin (Bin Nil 2 Nil) 1 (Bin Nil 3 (Bin Nil 4 Nil))
ab2 = Bin (Bin Nil 1 Nil) 2 (Bin (Bin Nil 1 Nil) 3 (Bin Nil 4 Nil))
ab3 = Bin (Bin Nil 1 Nil) 4 (Bin Nil 5 (Bin Nil 4 Nil))
cantNodos:: AB a -> Int
cantNodos = foldAB 0 (\i r d -> 1 + i + d)

mejorSegunAB :: (a -> a -> Bool) -> AB a -> a
mejorSegunAB f = extraer . foldAB Nothing (\i r d -> Just(mejorDeTres f r i d))
  where
    mejorDeTres :: (a -> a -> Bool) -> a -> Maybe a -> Maybe a -> a
    mejorDeTres f x Nothing Nothing = x
    mejorDeTres f x (Just y) Nothing = if f x y then x else y
    mejorDeTres f x Nothing (Just z) = if f x z then x else z
    mejorDeTres f x (Just y) (Just z) =
      let mejorYZ = if f y z then y else z
      in if f x mejorYZ then x else mejorYZ

    extraer :: Maybe a -> a
    extraer (Just v) = v
    extraer Nothing = error "El árbol está vacío"


--necesito un esquema de recursion primitiva, ya que deb acceder a los valores de los hijos de los nodos para compararlos, 
-- analogo a acceder a la cola de una lista con recr (que abstrae la recursion primitiva)
esABB:: Ord a => AB a -> Bool
esABB = recAB True (\reci i r recd d -> case i of
  Nil -> True
  Bin _ v _ -> v <= r
  && case d of
    Nil -> True
    Bin _ v _ -> r <= v
    && recd && reci)


--recursion primitiva en AB, analogo a recr en listas
recAB:: b -> (b -> AB a -> a -> b -> AB a -> b) -> AB a -> b
recAB fNil fBin Nil = fNil
recAB fNil fBin (Bin i r d) = fBin (rec i) i r (rec d) d where rec = recAB fNil fBin

ramas :: AB a -> [[a]]
ramas = foldAB [] (\i r d -> if null i && null d then [[r]] else map (r:) i ++ map (r:) d)

cantHojas:: AB a -> Int
cantHojas = foldAB 0 (\i r d -> if i == 0 && d == 0 then 1 else i + d)

espejo:: AB a -> AB a
espejo = foldAB Nil (\i r d -> Bin d r i)


esNil:: AB a -> Bool
esNil Nil = True
esNil (Bin _ _ _) = False

--evaluacion parcial de t2
mismaEstructura :: AB a -> AB b -> Bool
mismaEstructura t1 t2 = foldAB esNil (\ri _ rd -> \t -> case t of
  Nil -> False
  Bin i _ d -> ri i && rd d) t1 t2

data PPON = TextoPP String | IntPP Int | ObjetoPP [(String, PPON)]

pponAtomico :: PPON -> Bool
pponAtomico ppon = case ppon of
                    TextoPP s -> True
                    IntPP i -> True
                    ObjetoPP o -> False

pericles = ObjetoPP [("nombre", TextoPP "Pericles"), ("edad", IntPP 30)]
merlina = ObjetoPP [("nombre", TextoPP "Merlina"), ("edad", IntPP 24)]
addams = ObjetoPP [("0", pericles), ("1", merlina)]

pponObjetoSimple :: PPON -> Bool
pponObjetoSimple (ObjetoPP diccionario) = foldr(\(st, pp) rec -> pponAtomico pp && rec) True diccionario

data Doc = Vacio | Texto String Doc | Linea Int Doc

foldDoc:: b -> (String -> b -> b) -> (Int -> b -> b) -> Doc -> b
foldDoc fVacio fTexto fLinea doc = case doc of
  Vacio -> fVacio
  Texto s d -> fTexto s (rec d)
  Linea i d -> fLinea i (rec d)
  where rec = foldDoc fVacio fTexto fLinea

(<+>):: Doc -> Doc -> Doc
d1 <+> d2 = foldDoc d2 (\s d -> case d of
  Texto s' d' -> Texto (s ++ s') d'
  _ -> Texto s d) Linea d1



--intercalar:: Doc -> Doc -> String
--intercalar s doc = foldDoc ()


data Buffer a = Empty | Write Int a (Buffer a) | Read Int (Buffer a)

foldBuffer:: b -> (Int -> a -> b -> b) -> (Int -> b -> b) -> Buffer a -> b
foldBuffer fEmpty fWrite fRead buffer = case buffer of
  Empty -> fEmpty
  Write i x buf -> fWrite i x (rec buf)
  Read i buf -> fRead i (rec buf)
  where rec = foldBuffer fEmpty fWrite fRead

recBuffer:: b -> (Int -> a -> Buffer a -> b -> b) -> (Int -> Buffer a -> b -> b) -> Buffer a -> b
recBuffer fEmpty fWrite fRead buffer = case buffer of
    Empty -> fEmpty
    Write i a buf -> fWrite i a buf (rec buf)
    Read i buf -> fRead i buf (rec buf)
    where rec = recBuffer fEmpty fWrite fRead



buf = Write 1 "a" $ Write 2 "b" $ Write 1 "c" $ Empty

posicionesOcupadas:: Buffer a -> [Int]
posicionesOcupadas = foldBuffer [] (\i x rec -> union [i] rec) (\i rec -> filter (\e  -> e /= i) rec)

contenido:: Int -> Buffer a -> Maybe a
contenido i = foldBuffer Nothing (\n x rec -> if n == i then Just x else rec) (\n rec -> if n == i then Nothing else rec)

puedeCompletarLecturas:: Buffer a -> Bool
puedeCompletarLecturas = recBuffer True (\n x buf rec -> rec) (\n buf rec -> elem n (posicionesOcupadas buf) && rec)


--currificacion y aplicacion parcial
--deshacer:: Buffer a -> Int -> Buffer a
--deshacer = recBuffer const Empty (\n x buf rec -> \i -> if i == 0 then (Write n x buf) else rec (i - 1)) (\n buf rec -> \i -> if i == 0 then (Read n buf) else rec (i - 1) )

data Prop = Var String | No Prop | Y Prop Prop | O Prop Prop | Imp Prop Prop

type Valuacion = String -> Bool

foldProp:: (String -> b) -> (b -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b -> b) -> Prop -> b
foldProp fVar fNo fY fO fImp prop = case prop of
  Var s -> fVar s
  No p -> fNo  (rec p)
  Y p q -> fY (rec p) (rec q)
  O p q -> fO (rec p) (rec q)
  Imp p q -> fImp (rec p) (rec q)
  where rec = foldProp fVar fNo fY fO fImp

recProp:: (String -> b) -> (Prop -> b -> b) -> (Prop -> b -> Prop -> b -> b) -> (Prop -> b -> Prop -> b -> b) -> (Prop -> b -> Prop -> b -> b) -> Prop -> b
recProp fVar fNo fY fO fImp prop = case prop of
  Var s -> fVar s
  No p -> fNo p (rec p)
  Y p q -> fY p (rec p) q (rec q)
  O p q -> fO p (rec p) q (rec q)
  Imp p q -> fImp p (rec p) q (rec q)
  where rec = recProp fVar fNo fY fO fImp

p = O (Y (Var "Q") (Var "R")) (No (Var "Q"))

variables:: Prop -> [String]
variables = foldProp (\s -> [s]) id f f f where f = union  -- (\ recp recq -> union recp recq)  o si fuese (++) = (\recp recq -> recp ++ recq)
--nub elimina repetidos, seria nub.fold...., pero igual lo cambie por union

evaluarProp:: Valuacion -> Prop -> Bool
evaluarProp valuacion = foldProp valuacion not (&&) (||) (\ recp recq -> not recp || recq)

estaEnFNN:: Prop -> Bool
estaEnFNN = recProp (const True) (\p rec -> case p of
  Var s -> True && rec
  _ -> False) (\p recp q recq -> recp && recq) (\p recp q recq -> recp && recq) (\ p recp q recq -> False)

data RoseTree a = Rose a [RoseTree a]

foldRose:: (a -> [b] -> b) -> RoseTree a -> b
foldRose fRose (Rose a xs) = fRose a (map rec xs) where rec = foldRose fRose

hojasRose:: RoseTree a -> [a]
hojasRose = foldRose (\x hijos -> if null hijos then [x] else concat hijos)

distancias :: RoseTree a -> [Int]
distancias t = distanciasDesde 0 t
  where
    distanciasDesde :: Int -> RoseTree a -> [Int]
    distanciasDesde d (Rose _ hijos)
      | null hijos = [d]  -- soy hoja, devuelvo mi distancia
      | otherwise  = concatMap (distanciasDesde (d+1)) hijos

distancias2 :: RoseTree a -> [Int]
distancias2 = foldRose f
  where
    f :: a -> [[Int]] -> [Int]
    f _ hijosRes
      | null hijosRes = [0]  -- soy hoja, distancia 0
      | otherwise     = concatMap (map (+1)) hijosRes  -- sumo 1 a cada distancia de mis hijos

alturaRose :: RoseTree a -> Int
alturaRose = foldRose f
  where
    f :: a -> [Int] -> Int
    f _ hijosAlturas
      | null hijosAlturas = 1  -- Si es hoja, su altura es 1
      | otherwise = 1 + maximum hijosAlturas  -- La altura es 1 + la máxima altura de los hijos
