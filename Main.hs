-- ============================================================================
-- Módulo Main
--
-- Punto de entrada del programa: muestra el menú de consola.
-- ============================================================================

module Main (main) where

import Menu (menu)

-- Arranca el juego mostrando el menú
main :: IO ()
main = menu