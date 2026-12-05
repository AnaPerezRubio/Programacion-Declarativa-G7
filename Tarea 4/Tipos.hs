module Tipos
    ( Vector2
    , BoundingBox
    , EstadoJuego(..)
    , Accion(..)
    , Celda(..)
    , Grid
    , anchoBaldosa
    , altoBaldosa
    , yBaseNivel
    , gravedad
    , parsearCelda
    , parsearGrid
    , esSolido
    , sumaVectores
    , escalarVector
    , splitOn
    , trim
    ) where

anchoBaldosa :: Float
anchoBaldosa = 140.0

altoBaldosa :: Float
altoBaldosa = 40.0

yBaseNivel :: Float
yBaseNivel = -225.0

gravedad :: Float
gravedad = -400.0

-- Definición del tipo Celda con data.
data Celda = Solido | Vacio | META | InicioEnemigo String
    deriving (Eq, Show)

data EstadoJuego = Jugando | PierdeVida | GameOver | NivelCompletado
    deriving (Eq, Show)

type Grid = [[Celda]]
type Vector2 = (Float, Float)
type BoundingBox = (Float, Float, Float, Float)

data Accion = Caminar | SaltarSubiendo | SaltarCayendo | Agachar | Parado
    deriving (Eq, Ord, Show)

-- Convierte un caracter en su correspondiente tipo Celda.
parsearCelda :: Char -> Celda
parsearCelda '#' = Solido
parsearCelda '.' = Vacio
parsearCelda 'M' = META
parsearCelda c   = InicioEnemigo [c]

-- Convierte una lista de cadenas en una cuadrícula de celdas.
parsearGrid :: [String] -> Grid
parsearGrid = map (map parsearCelda)

-- Comprueba si una celda es sólida.
esSolido :: Celda -> Bool
esSolido Solido = True
esSolido _      = False

-- Suma componente a componente dos vectores/puntos 2D.
sumaVectores :: Vector2 -> Vector2 -> Vector2
sumaVectores (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

-- Multiplica un vector/punto 2D por un factor escalar.
escalarVector :: Float -> Vector2 -> Vector2
escalarVector k (x, y) = (k * x, k * y)

-- Divide una cadena en trozos cada vez que aparece un carácter separador dado.
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (x:xs)
    | x == sep  = "" : resto
    | otherwise = (x : head resto) : tail resto
  where
    resto = splitOn sep xs

-- Elimina los espacios en blanco al principio y al final de una cadena.
trim :: String -> String
trim = dropWhile esEspacio . reverse . dropWhile esEspacio . reverse
  where
    esEspacio c = c == ' ' || c == '\t' || c == '\n' || c == '\r'