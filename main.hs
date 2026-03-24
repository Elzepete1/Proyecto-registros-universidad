-- main.hs
import System.IO
import Data.List (find)
import System.Directory (doesFileExist)
import Data.Char (isDigit)
import Text.Read (readMaybe)

-- Colores ANSI
azul, verde, rojo, amarillo, reset :: String
azul = "\ESC[34m"
verde = "\ESC[32m"
rojo = "\ESC[31m"
amarillo = "\ESC[33m"
reset = "\ESC[0m"

-- ESTRUCTURA DE DATOS
data Estudiante = Estudiante {
    idEstudiante :: String,
    horaEntrada  :: Int,    -- minutos desde medianoche
    horaSalida   :: Int,    -- minutos desde medianoche
    estaPresente :: Bool
} deriving (Show, Read, Eq)

-- FUNCIONES DE TIEMPO
hhmmToMinutos :: Int -> Int
hhmmToMinutos hhmm = (hhmm `div` 100) * 60 + (hhmm `mod` 100)

minutosAHHMM :: Int -> String
minutosAHHMM mins =
    let h = mins `div` 60
        m = mins `mod` 60
    in (if h < 10 then "0" else "") ++ show h ++ ":" ++ (if m < 10 then "0" else "") ++ show m

formatearDuracion :: Int -> String
formatearDuracion totalMinutos =
    let horas = div totalMinutos 60
        minutos = mod totalMinutos 60
    in show horas ++ " horas y " ++ show minutos ++ " minutos"

-- Leer Int seguro
leerInt :: IO Int
leerInt = do
    input <- fmap (filter isDigit) getLine
    case readMaybe input of
      Just n  -> return n
      Nothing -> putStrLn "Entrada inválida, ingresa solo números." >> leerInt

-- GESTIÓN DE ARCHIVOS
guardarDatos :: [Estudiante] -> IO ()
guardarDatos lista = do
    writeFile "University.txt" (show lista)
    putStrLn ">>> Datos guardados exitosamente."

cargarDatos :: IO [Estudiante]
cargarDatos = do
    existe <- doesFileExist "University.txt"
    if existe
        then do
            contenido <- readFile "University.txt"
            let lista = if null (words contenido) then [] else read contenido
            length contenido `seq` return lista
        else return []

-- MENÚ
ejecutarMenu :: [Estudiante] -> IO ()
ejecutarMenu listaActual = do
    putStrLn (azul ++ "\n--- SISTEMA DE REGISTRO UNIVERSITARIO ---" ++ reset)
    putStrLn "1. Registrar Entrada (Check In)"
    putStrLn "2. Buscar Estudiante por ID"
    putStrLn "3. Registrar Salida (Check Out)"
    putStrLn "4. Listar Estudiantes"
    putStrLn "5. Salir"
    putStr "Seleccione una opción: "
    hFlush stdout
    opcion <- getLine

    case opcion of
        "1" -> checkIn listaActual >>= \db -> ejecutarMenu db
        "2" -> buscarEstudiante listaActual >> ejecutarMenu listaActual
        "3" -> checkOut listaActual >>= \db -> ejecutarMenu db
        "4" -> listarEstudiantes listaActual >> ejecutarMenu listaActual
        "5" -> putStrLn (amarillo ++ "Cerrando sistema. ¡Hasta luego!" ++ reset)
        _   -> putStrLn (rojo ++ "Opción no válida." ++ reset) >> ejecutarMenu listaActual

-- FUNCIONES DE OPERACIONES
checkIn :: [Estudiante] -> IO [Estudiante]
checkIn db = do
    putStr "ID del Estudiante: " >> hFlush stdout
    idIn <- getLine
    -- Validación: solo se permite checkin si existe en la base
    case find (\e -> idEstudiante e == idIn) db of
      Just _ -> do
          putStr "Hora de entrada (HHMM, ej: 0830): " >> hFlush stdout
          hInStr <- getLine
          let hIn = hhmmToMinutos (read hInStr :: Int)
          let nuevo = Estudiante idIn hIn 0 True
          let nuevaLista = nuevo : filter (\e -> idEstudiante e /= idIn) db
          putStrLn $ verde ++ "Ingreso registrado para ID " ++ idIn ++ reset
          guardarDatos nuevaLista
          return nuevaLista
      Nothing -> putStrLn (rojo ++ "Usuario no pertenece a la U" ++ reset) >> return db

checkOut :: [Estudiante] -> IO [Estudiante]
checkOut db = do
    putStr "ID para salida: " >> hFlush stdout
    idSal <- getLine
    case find (\e -> idEstudiante e == idSal && estaPresente e) db of
      Just e -> do
          putStr "Hora de salida (HHMM, ej: 1445): " >> hFlush stdout
          hOutStr <- getLine
          let hOut = hhmmToMinutos (read hOutStr :: Int)
              eMod = e { horaSalida = hOut, estaPresente = False }
              nuevaLista = map (\x -> if idEstudiante x == idSal then eMod else x) db
          putStrLn $ rojo ++ "Salida registrada para ID " ++ idSal ++ reset
          putStrLn $ "Tiempo total: " ++ formatearDuracion (horaSalida eMod - horaEntrada eMod)
          guardarDatos nuevaLista
          return nuevaLista
      Nothing -> putStrLn (rojo ++ "Usuario no pertenece a la U o no tiene entrada registrada" ++ reset) >> return db

buscarEstudiante :: [Estudiante] -> IO ()
buscarEstudiante db = do
    putStr "ID a buscar: " >> hFlush stdout
    idBusq <- getLine
    case find (\e -> idEstudiante e == idBusq) db of
      Just e -> putStrLn $ "Estado: " ++ (if estaPresente e then verde ++ "DENTRO" ++ reset else rojo ++ "FUERA" ++ reset)
      Nothing -> putStrLn (rojo ++ "Usuario no pertenece a la U" ++ reset)

listarEstudiantes :: [Estudiante] -> IO ()
listarEstudiantes db = do
    putStrLn "\n--- LISTA DE ESTUDIANTES ---"
    mapM_ (\e -> putStrLn $
        idEstudiante e
        ++ " | Entrada: " ++ minutosAHHMM (horaEntrada e)
        ++ " | Salida: " ++ (if horaSalida e == 0 then "--:--" else minutosAHHMM (horaSalida e))
        ++ " | Estado: " ++ (if estaPresente e then verde ++ "DENTRO" ++ reset else rojo ++ "FUERA" ++ reset)
        ) db

-- PUNTO DE INICIO
main :: IO ()
main = do
    putStrLn (azul ++ "Iniciando sistema..." ++ reset)
    listaInicial <- cargarDatos
    ejecutarMenu listaInicial