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
-- TAD
-- ============================================================================

data Dic k v = H | N (Dic k v) k v (Dic k v)
     
-- ============================================================================
-- INTERFAZ
-- ============================================================================

-- Crea un dicionario vacío
vacio :: Dic k v
vacio = H

-- Comprueba si un diccionario está vacío.
esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

-- Inserta un par (clave, valor) al final del diccionario.
inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N izq k1 v1 dch) 
  | k < k1    = N (inserta k v izq) k1 v1 dch
  | k > k1    = N izq k1 v1 (inserta k v dch)
  | otherwise = N izq k v dch

-- Dada una clave, busca el valor correspondiente, si no lo encuentra, devuelve Nothing.
busca :: Ord k => k -> Dic k v -> Maybe v 
busca _ H = Nothing
busca k (N izq k1 v1 dch)
  | k < k1    = busca k izq
  | k > k1    = busca k dch
  | otherwise = Just v1

-- Elimina el par asociado a una clave dada.
borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N izq k1 v1 dch) 
  | k < k1    = N (borra k izq) k1 v1 dch
  | k > k1    = N izq k1 v1 (borra k dch)
  | otherwise = une izq dch
    where
      -- Pone el par mínimo del subárbol derecho en el nodo y lo elimina de este.
      une :: Ord k => Dic k v -> Dic k v -> Dic k v
      une i H = i 
      une H d = d 
      une i d = N i minK minV (borraMin d)
        where (minK, minV) = minimo d
      
      -- Obtiene el par con clave menor de un diccionario.
      minimo :: Ord k => Dic k v -> (k, v)
      minimo (N H kM vM _) = (kM, vM)
      minimo (N i _ _ _)   = minimo i
      minimo H             = error "Diccionario vacio (no debe ocurrir)."
      
      -- Elimina el par con clave menor de un diccionario.
      borraMin :: Dic k v -> Dic k v
      borraMin (N H _ _ d)   = d 
      borraMin (N i kB vB d) = N (borraMin i) kB vB d 
      borraMin H             = H

-- Devuelve la lista de claves de un diccionario, ordenadas de menor a mayor. 
claves :: Dic k v -> [k]
claves H           = []
claves (N i k _ d) = claves i ++ [k] ++ claves d

-- Convierte un diccionario a una lista de pares (clave,valor).
aLista :: Dic k v -> [(k,v)]
aLista H           = []
aLista (N i k v d) = aLista i ++ [(k,v)] ++ aLista d 

-- Inversa de aLista, convierte una lista de tuplas en un diccionario.
deLista :: Ord k => [(k,v)] -> Dic k v
deLista = foldl (\ac (k, v) -> inserta k v ac) vacio

-- ============================================================================
-- INSTANCIAS
-- ============================================================================

-- Mostrar un diccionario como {clave:valor}
instance (Show k, Show v) => Show (Dic k v) where
  show d = "{" ++ intercalate ", " showParejas ++ "}"
    where showParejas = map (\(k, v) -> show k ++ ":" ++ show v) (aLista d)

-- Dos diccionarios son iguales si tienen los mismos pares, sin importar la forma interna.
instance (Eq k, Eq v) => Eq (Dic k v) where
  d1 == d2 = aLista d1 == aLista d2
  
instance Functor (Dic k) where
  fmap _ H = H
  fmap f (N i k v d) = N (fmap f i) k (f v) (fmap f d)