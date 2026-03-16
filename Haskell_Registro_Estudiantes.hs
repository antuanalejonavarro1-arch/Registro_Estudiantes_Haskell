import System.IO
import Data.List

archivo :: FilePath
archivo = "University.txt"

main :: IO ()
main = menu

menu :: IO ()
menu = do
    putStrLn ""
    putStrLn "===================================="
    putStrLn " SISTEMA DE REGISTRO UNIVERSITARIO "
    putStrLn "===================================="
    putStrLn "0. Tutorial"
    putStrLn "1. Check In"
    putStrLn "2. Check Out"
    putStrLn "3. Buscar estudiante"
    putStrLn "4. Listar registros"
    putStrLn "5. Borrar todos los registros"
    putStrLn "6. Salir"
    putStrLn "------------------------------------"
    putStr "Opcion: "

    opcion <- getLine

    case opcion of
        "0" -> tutorial >> menu
        "1" -> checkIn >> menu
        "2" -> checkOut >> menu
        "3" -> buscar >> menu
        "4" -> listar >> menu
        "5" -> borrar >> menu
        "6" -> putStrLn "Programa finalizado."
        _   -> putStrLn "Opcion invalida." >> menu


tutorial :: IO ()
tutorial = do
    putStrLn ""
    putStrLn "===== TUTORIAL ====="
    putStrLn "1. Check In -> registra la entrada de un estudiante."
    putStrLn "2. Check Out -> registra la salida."
    putStrLn "3. Buscar -> muestra registros y tiempo dentro."
    putStrLn "Formato de hora: HH:MM"
    putStrLn "Ejemplo: 14:30"


checkIn :: IO ()
checkIn = do
    putStrLn ""
    putStrLn "===== CHECK IN ====="

    putStrLn "ID del estudiante:"
    idEst <- getLine

    putStrLn "Nombre del estudiante:"
    nombre <- getLine

    putStrLn "Hora de entrada (HH:MM):"
    hora <- getLine

    contenido <- readFile archivo
    length contenido `seq` return ()

    let registros = lines contenido
    let estudiante = filter (isPrefixOf (idEst ++ "|")) registros

    let entradas = filter (isInfixOf "|IN") estudiante
    let salidas = filter (isInfixOf "|OUT") estudiante

    if length entradas > length salidas
        then putStrLn "Error: el estudiante ya esta dentro."
        else do
            appendFile archivo (idEst ++ "|" ++ nombre ++ "|" ++ hora ++ "|IN\n")
            putStrLn "Entrada registrada."


checkOut :: IO ()
checkOut = do
    putStrLn ""
    putStrLn "===== CHECK OUT ====="

    putStrLn "ID del estudiante:"
    idEst <- getLine

    putStrLn "Hora de salida (HH:MM):"
    horaSalida <- getLine

    contenido <- readFile archivo
    length contenido `seq` return ()

    let registros = lines contenido
    let estudiante = filter (isPrefixOf (idEst ++ "|")) registros

    if null estudiante
        then putStrLn "Error: el estudiante no tiene una entrada registrada."
        else do

            let entradas = filter (isInfixOf "|IN") estudiante
            let salidas = filter (isInfixOf "|OUT") estudiante

            if length entradas <= length salidas
                then putStrLn "Error: no hay entrada pendiente."
                else do

                    let ultimaEntrada = last entradas
                    let partes = split '|' ultimaEntrada

                    let nombre = partes !! 1
                    let horaEntrada = partes !! 2

                    let minutos = calcularMinutos horaEntrada horaSalida

                    if minutos <= 0
                        then putStrLn "Error: la salida debe ser posterior a la entrada."
                        else do
                            appendFile archivo (idEst ++ "|" ++ nombre ++ "|" ++ horaSalida ++ "|OUT\n")

                            putStrLn ("Estudiante: " ++ nombre)
                            putStrLn ("Tiempo dentro: " ++ formatoTiempo minutos)


buscar :: IO ()
buscar = do
    putStrLn ""
    putStrLn "===== BUSCAR ESTUDIANTE ====="

    putStrLn "Ingrese ID:"
    idEst <- getLine

    contenido <- readFile archivo
    length contenido `seq` return ()

    let registros = lines contenido
    let encontrados = filter (isPrefixOf (idEst ++ "|")) registros

    if null encontrados
        then putStrLn "No se encontraron registros."
        else do
            mapM_ putStrLn encontrados
            calcularTiempo encontrados


listar :: IO ()
listar = do
    putStrLn ""
    putStrLn "===== REGISTROS ====="

    contenido <- readFile archivo
    let registros = lines contenido

    if null registros
        then putStrLn "No hay registros."
        else mapM_ putStrLn registros


borrar :: IO ()
borrar = do
    putStrLn ""
    putStrLn "¿Seguro que deseas borrar todos los registros? (si/no)"
    confirm <- getLine

    if confirm == "si"
        then writeFile archivo "" >> putStrLn "Registros eliminados."
        else putStrLn "Operacion cancelada."


calcularTiempo :: [String] -> IO ()
calcularTiempo registros = do

    let entradas = filter (isInfixOf "|IN") registros
    let salidas = filter (isInfixOf "|OUT") registros

    if null entradas
        then return ()
        else if length entradas > length salidas
            then putStrLn "El estudiante esta actualmente dentro."
            else do

                let partesIn = split '|' (last entradas)
                let partesOut = split '|' (last salidas)

                let hEntrada = partesIn !! 2
                let hSalida = partesOut !! 2

                let minutos = calcularMinutos hEntrada hSalida

                putStrLn ("Tiempo dentro: " ++ formatoTiempo minutos)


calcularMinutos :: String -> String -> Int
calcularMinutos entrada salida =
    let (h1,m1) = leerHora entrada
        (h2,m2) = leerHora salida
    in (h2*60 + m2) - (h1*60 + m1)


formatoTiempo :: Int -> String
formatoTiempo minutos =
    let h = minutos `div` 60
        m = minutos `mod` 60
    in dosDigitos h ++ ":" ++ dosDigitos m


dosDigitos :: Int -> String
dosDigitos n
    | n < 10 = '0':show n
    | otherwise = show n


leerHora :: String -> (Int,Int)
leerHora s =
    let [h,m] = split ':' s
    in (read h, read m)


split :: Char -> String -> [String]
split _ [] = [""]
split c (x:xs)
    | x == c = "" : resto
    | otherwise = (x : head resto) : tail resto
  where
    resto = split c xs