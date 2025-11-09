{-
Universidad del Valle de Guatemala
Laboratorio No. 12 - Programacion Funcional
Solucion en Haskell para 2 puntos extra
-}

import Data.List (sortBy)
import Data.Ord (comparing)

-- Ejercicio 1: Ordenar diccionarios por key
data Car = Car { make :: String
               , model :: Int
               , color :: String
               } deriving (Show, Eq)

ejercicio1 :: IO ()
ejercicio1 = do
    putStrLn $ replicate 60 '='
    putStrLn "EJERCICIO 1: Ordenar lista de diccionarios"
    putStrLn $ replicate 60 '='
    
    let cars = [ Car "Nokia" 216 "Black"
               , Car "Mi Max" 2 "Gold"
               , Car "Samsung" 7 "Blue"
               ]
    
    putStrLn "\nLista original:"
    mapM_ print cars
    
    let sortedByModel = sortBy (\x y -> compare (model x) (model y)) cars
    
    putStrLn "\nLista ordenada por 'model':"
    mapM_ print sortedByModel

-- Ejercicio 2: Potencia n-esima
ejercicio2 :: IO ()
ejercicio2 = do
    putStrLn $ "\n" ++ replicate 60 '='
    putStrLn "EJERCICIO 2: Potencia n-esima de elementos"
    putStrLn $ replicate 60 '='
    
    let numeros = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    
    putStrLn $ "\nLista original: " ++ show numeros
    
    let n = 3
    let potencias = map (\x -> x ^ n) numeros
    
    putStrLn $ "Potencia n=" ++ show n ++ ": " ++ show potencias

-- Ejercicio 3: Transponer matriz
ejercicio3 :: IO ()
ejercicio3 = do
    putStrLn $ "\n" ++ replicate 60 '='
    putStrLn "EJERCICIO 3: Transponer matriz"
    putStrLn $ replicate 60 '='
    
    let matrizX = [ [1, 2, 3]
                  , [4, 5, 6]
                  , [7, 8, 9]
                  ]
    
    putStrLn "\nMatriz original X:"
    mapM_ print matrizX
    
    let transpose' [] = []
        transpose' ([]:_) = []
        transpose' xss = map (\xs -> head xs) xss : transpose' (map (\xs -> tail xs) xss)
    
    let transpuesta = transpose' matrizX
    
    putStrLn "\nMatriz transpuesta X^T:"
    mapM_ print transpuesta

-- Ejercicio 4: Eliminar elementos
ejercicio4 :: IO ()
ejercicio4 = do
    putStrLn $ "\n" ++ replicate 60 '='
    putStrLn "EJERCICIO 4: Eliminar elementos indicados"
    putStrLn $ replicate 60 '='
    
    let listaOriginal = ["rojo", "verde", "azul", "amarillo", "gris", "blanco", "negro"]
    let elementosABorrar = ["amarillo", "cafe", "blanco"]
    
    putStrLn $ "\nLista original: " ++ show listaOriginal
    putStrLn $ "Elementos a borrar: " ++ show elementosABorrar
    
    let listaFiltrada = filter (\x -> not (x `elem` elementosABorrar)) listaOriginal
    
    putStrLn $ "Lista resultante: " ++ show listaFiltrada

-- Main
main :: IO ()
main = do
    putStrLn "\nLABORATORIO 12 - HASKELL"
    ejercicio1
    ejercicio2
    ejercicio3
    ejercicio4
    putStrLn "\nLABORATORIO COMPLETADO\n"