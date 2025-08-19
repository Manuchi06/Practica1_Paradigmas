import Data.Time.Clock
import Data.List
import System.IO
import Control.Exception
import Control.Concurrent (threadDelay)
import Data.Maybe (mapMaybe)

-- Definición del tipo de datos para representar la información de un libro prestado
data Libro = Libro {
    codigo :: String,
    prestamo :: UTCTime,
    devolucion :: Maybe UTCTime
} deriving (Show, Read)

-- Registrar préstamo (Check Out)
registrarPrestamo :: String -> UTCTime -> [Libro] -> [Libro]
registrarPrestamo cod tiempo biblioteca =
    Libro cod tiempo Nothing : biblioteca

-- Registrar devolución (Check In)
registrarDevolucion :: String -> UTCTime -> [Libro] -> [Libro]
registrarDevolucion cod tiempo biblioteca =
    map (\l -> if cod == codigo l then l { devolucion = Just tiempo } else l) biblioteca

-- Buscar libro por código
buscarLibro :: String -> [Libro] -> Maybe Libro
buscarLibro cod biblioteca =
    find (\l -> cod == codigo l && isNothing (devolucion l)) biblioteca
    where
        isNothing Nothing = True
        isNothing _       = False

-- Calcular duración del préstamo
duracionPrestamo :: Libro -> UTCTime -> NominalDiffTime
duracionPrestamo libro tiempoActual =
    case devolucion libro of
        Just tiempoDev -> diffUTCTime tiempoDev (prestamo libro)
        Nothing        -> diffUTCTime tiempoActual (prestamo libro)

-- Guardar información en archivo
guardarBiblioteca :: [Libro] -> IO ()
guardarBiblioteca biblioteca = do
    resultado <- reintentar 5 (writeFile "Library.txt" (unlines (map mostrarLibro biblioteca)))
    case resultado of
        Left ex -> putStrLn $ "Error guardando biblioteca: " ++ show ex
        Right _ -> putStrLn "Biblioteca guardada en Library.txt."

-- Reintentos en caso de error
reintentar :: Int -> IO a -> IO (Either IOException a)
reintentar 0 accion = catch (accion >>= return . Right) (\(ex :: IOException) -> return (Left ex))
reintentar n accion = do
    resultado <- catch (accion >>= return . Right) (\(ex :: IOException) -> return (Left ex))
    case resultado of
        Left _ -> do
            threadDelay 1000000
            reintentar (n - 1) accion
        Right val -> return (Right val)

-- Cargar información desde archivo
cargarBiblioteca :: IO [Libro]
cargarBiblioteca = do
    resultado <- try (readFile "Library.txt") :: IO (Either IOException String)
    case resultado of
        Left _ -> return []
        Right contenido -> return (map read (lines contenido))

-- Mostrar libro como String (ahora usa Show directamente)
mostrarLibro :: Libro -> String
mostrarLibro = show

-- Leer registros de Library.txt (usa read directamente)
leerBiblioteca :: IO [Libro]
leerBiblioteca = do
    contenido <- readFile "Library.txt"
    return (map read (lines contenido))

-- Menú principal
cicloPrincipal :: [Libro] -> IO ()
cicloPrincipal biblioteca = do
    putStrLn "\nSeleccione una opción:"
    putStrLn "1. Registrar préstamo de libro"
    putStrLn "2. Registrar devolución de libro"
    putStrLn "3. Buscar libro por código"
    putStrLn "4. Listar libros prestados"
    putStrLn "5. Salir"

    opcion <- getLine
    case opcion of
        "1" -> do
            putStrLn "Ingrese el código del libro:"
            cod <- getLine
            tiempoActual <- getCurrentTime
            let bibliotecaAct = registrarPrestamo cod tiempoActual biblioteca
            putStrLn $ "Libro con código " ++ cod ++ " prestado."
            guardarBiblioteca bibliotecaAct
            cicloPrincipal bibliotecaAct

        "2" -> do
            putStrLn "Ingrese el código del libro a devolver:"
            cod <- getLine
            tiempoActual <- getCurrentTime
            let bibliotecaAct = registrarDevolucion cod tiempoActual biblioteca
            putStrLn $ "Libro con código " ++ cod ++ " devuelto."
            guardarBiblioteca bibliotecaAct
            cicloPrincipal bibliotecaAct

        "3" -> do
            putStrLn "Ingrese el código del libro a buscar:"
            cod <- getLine
            case buscarLibro cod biblioteca of
                Just libro -> do
                    tiempoActual <- getCurrentTime
                    let tiempoTotal = duracionPrestamo libro tiempoActual
                    putStrLn $ "Libro con código " ++ cod ++ " está prestado."
                    putStrLn $ "Tiempo de préstamo: " ++ show tiempoTotal ++ " segundos."
                Nothing -> putStrLn "Libro no encontrado o ya devuelto."
            cicloPrincipal biblioteca

        "4" -> do
            putStrLn "Lista de libros prestados actualmente:"
            bibliotecaAct <- leerBiblioteca
            mapM_ print bibliotecaAct
            cicloPrincipal bibliotecaAct

        "5" -> putStrLn "¡Hasta luego!"
        _ -> do
            putStrLn "Opción no válida."
            cicloPrincipal biblioteca

-- Función principal
main :: IO ()
main = do
    biblioteca <- cargarBiblioteca
    putStrLn "¡Bienvenido al Sistema de Gestión de Préstamos de Biblioteca!"
    cicloPrincipal biblioteca

