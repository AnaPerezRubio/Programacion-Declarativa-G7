-- ============================================================================
-- Módulo Dic (TAD)
--
-- Implementación de diccionario como árbol binario. 
-- ============================================================================

module Dic (
    -- TIPO
    Dic,
    -- INTERFAZ
    vacio,
    esVacio,
    inserta,
    busca,
    borra,
    claves,
    aLista,
    deLista
  ) where

import Data.List (intercalate)

-- ============================================================================
-- TIPO 
-- ============================================================================

data Dic k v = H | N (Dic k v) k v (Dic k v)

-- ============================================================================
-- INTERFAZ 
-- ============================================================================

-- Mostrar un diccionario como {clave:valor}
instance (Show k, Show v) => Show (Dic k v) where
  show d = "{" ++ intercalate ", " showParejas ++ "}"
    where showParejas = map (\(k, v) -> show k ++ ":" ++ show v) (aLista d)

-- Dos diccionarios son iguales si tienen los mismos pares, sin importar la forma interna.
instance (Eq k, Eq v) => Eq (Dic k v) where
  d1 == d2 = aLista d1 == aLista d2

instance Functor (Dic k) where
    fmap _ H           = H
    fmap f (N i k v d) = N (fmap f i) k (f v) (fmap f d)

-- Devuelve un diccionario vacío.
vacio :: Dic k v
vacio = H

-- Comprueba si un diccionario está vacío.
esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

-- Inserta o actualiza un par clave-valor en el diccionario.
inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N i c val d)
    | k < c     = N (inserta k v i) c val d
    | k > c     = N i c val (inserta k v d)
    | otherwise = N i k v d

-- Busca el valor asociado a una clave en el diccionario.
busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N i c val d)
    | k < c     = busca k i
    | k > c     = busca k d
    | otherwise = Just val

-- Elimina una clave y su valor del diccionario.
borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N i c val d)
    | k < c     = N (borra k i) c val d
    | k > c     = N i c val (borra k d)
    | otherwise = une i d

-- Une dos subárboles tras eliminar su raíz.
une :: Dic k v -> Dic k v -> Dic k v
une H d = d
une i H = i
une i d = let (km, vm) = minimo d
          in N i km vm (borraMin d)

-- Obtiene el par clave-valor mínimo de un árbol no vacío.
minimo :: Dic k v -> (k, v)
minimo (N H k v _) = (k, v)
minimo (N i _ _ _) = minimo i
minimo H           = error "minimo: diccionario vacio"

-- Elimina el elemento mínimo de un árbol no vacío.
borraMin :: Dic k v -> Dic k v
borraMin (N H _ _ d) = d
borraMin (N i k v d) = N (borraMin i) k v d
borraMin H           = H

-- Devuelve las claves del diccionario en orden creciente.
claves :: Dic k v -> [k]
claves d = map fst (aLista d)

-- Devuelve los pares clave-valor ordenados por clave creciente.
aLista :: Dic k v -> [(k, v)]
aLista H           = []
aLista (N i k v d) = aLista i ++ [(k, v)] ++ aLista d

-- Construye un diccionario a partir de una lista de pares.
deLista :: Ord k => [(k, v)] -> Dic k v
deLista = foldl (\acc (k, v) -> inserta k v acc) vacio
