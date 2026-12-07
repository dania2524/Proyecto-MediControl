{-# LANGUAGE ForeignFunctionInterface #-}

module Diseno where

import Graphics.Win32
import Data.Int (Int32)
import Data.Word (Word32)
import Data.Time
import Foreign.Ptr
import Foreign.C.String
import Text.Read (readMaybe)
import Text.Printf (printf)
import System.Directory (doesFileExist, makeAbsolute)
import System.Environment (getExecutablePath)

-- FUNCIONES NATIVAS DE WINDOWS

foreign import ccall unsafe "CreateFontW"
    crearFuenteWin32
        :: Int32 -> Int32 -> Int32
        -> Int32 -> Int32
        -> Word32 -> Word32 -> Word32
        -> Word32 -> Word32 -> Word32
        -> Word32 -> Word32
        -> CWString -> IO HFONT

foreign import ccall unsafe "DeleteObject"
    eliminarObjetoWin32
        :: Ptr () -> IO Int32

foreign import ccall unsafe "CreateRoundRectRgn"
    crearRegionRedonda
        :: Int32 -> Int32
        -> Int32 -> Int32
        -> Int32 -> Int32
        -> IO (Ptr ())

foreign import ccall safe "SetWindowRgn"
    establecerRegionVentana
        :: HWND -> Ptr () -> Int32
        -> IO Int32

-- PALETA DE COLORES (lila pastel)

colorFondo :: COLORREF
colorFondo = rgb 247 243 255

colorMenu :: COLORREF
colorMenu = rgb 233 224 250

colorBoton :: COLORREF
colorBoton = rgb 205 189 242

colorSeleccionado :: COLORREF
colorSeleccionado = rgb 178 154 228

colorTexto :: COLORREF
colorTexto = rgb 58 38 96

colorSecundario :: COLORREF
colorSecundario = rgb 120 90 170

colorVerde :: COLORREF
colorVerde = rgb 168 214 190

colorPendiente :: COLORREF
colorPendiente = rgb 252 232 214

colorLila :: COLORREF
colorLila = rgb 214 200 246

colorBlanco :: COLORREF
colorBlanco = rgb 255 255 255

colorRosaSuave :: COLORREF
colorRosaSuave = rgb 238 230 252

colorCampo :: COLORREF
colorCampo = rgb 252 250 255

colorBorde :: COLORREF
colorBorde = rgb 178 154 228

-- DIMENSIONES

anchoVentana :: Int
anchoVentana = 1050

altoVentana :: Int
altoVentana = 720

-- LIENZO DE DISENO: el contenido se dibuja en estas
-- coordenadas y luego se escala al tamano real de la
-- ventana (pantalla completa, alta resolucion, etc.)

anchoBase :: Double
anchoBase = 1034

altoBase :: Double
altoBase = 676

-- TAMANO DEL LOGO EN LA PANTALLA DE BIENVENIDA

tamanoLogo :: Int
tamanoLogo = 160

anchoMenu :: Int
anchoMenu = 230

anchoBoton :: Int
anchoBoton = 200

altoBoton :: Int
altoBoton = 45

separacionBotones :: Int
separacionBotones = 55

-- BORDES REDONDEADOS

radioBotones :: Int32
radioBotones = 45

radioTarjetas :: Int32
radioTarjetas = 40

radioCampos :: Int32
radioCampos = 30

radioProgreso :: Int32
radioProgreso = 30

redondearControl
    :: HWND
    -> Int32
    -> Int32
    -> Int32
    -> IO ()

redondearControl control ancho alto radio = do

    let diametro =
            max 1 (min radio (min ancho alto))

    region <- crearRegionRedonda
        0 0
        (ancho + 1)
        (alto + 1)
        diametro
        diametro

    if region == nullPtr
        then return ()
        else do

            resultado <- establecerRegionVentana
                control region 1

            if resultado == 0
                then do
                    _ <- eliminarObjetoWin32 region
                    return ()
                else return ()

-- TIPOGRAFIA

fuentePrincipal :: String
fuentePrincipal = "Segoe UI"

tamanoTitulo :: Int
tamanoTitulo = 26

tamanoSubtitulo :: Int
tamanoSubtitulo = 18

tamanoTexto :: Int
tamanoTexto = 17

tamanoContador :: Int
tamanoContador = 32

tamanoBienvenida :: Int
tamanoBienvenida = 42

crearFuente :: Int -> Bool -> IO HFONT

crearFuente tamano negrita =
    withCWString fuentePrincipal $ \fuente ->
        crearFuenteWin32
            (negate (fromIntegral tamano))
            0
            0
            0
            (if negrita then 700 else 400)
            0
            0
            0
            1
            0
            0
            5
            0
            fuente

aplicarFuente :: HWND -> HFONT -> IO ()

aplicarFuente control fuente = do

    _ <- sendMessage
        control
        0x0030
        (fromIntegral (ptrToIntPtr fuente))
        1

    return ()

eliminarFuente :: HFONT -> IO ()

eliminarFuente fuente = do

    _ <- eliminarObjetoWin32 (castPtr fuente)

    return ()

-- INFORMACION DEL SISTEMA

nombreSistema :: String
nombreSistema = "MediControl"

versionSistema :: String
versionSistema = "Version 1.0"

descripcionSistema :: String
descripcionSistema =
    "Sistema de control de medicamentos y horarios"

mensajeBienvenida :: String
mensajeBienvenida = "BIENVENIDO a MediControl"

mensajeBienestar :: String
mensajeBienestar = ""

tituloBienvenida :: String
tituloBienvenida = "BIENVENIDO"

textoIngresar :: String
textoIngresar = "Ingresar"

rutaIcono :: FilePath
rutaIcono = "recursos/MediControl.ico"

obtenerRutaIcono :: IO FilePath
obtenerRutaIcono = do

    ruta <- makeAbsolute rutaIcono

    existe <- doesFileExist ruta

    if existe
        then return ruta
        else do

            ejecutable <- getExecutablePath

            let carpeta =
                    reverse
                        (dropWhile
                            (\c -> c /= '\\' && c /= '/')
                            (reverse ejecutable))

            return (carpeta ++ rutaIcono)

-- SALUDO AUTOMATICO SIN HOLA

saludoSegunHora :: Int -> String

saludoSegunHora hora

    | hora >= 5 && hora < 12 =
        "¡Buenos días!"

    | hora >= 12 && hora < 19 =
        "¡Buenas tardes!"

    | otherwise =
        "¡Buenas noches!"

obtenerSaludo :: IO String

obtenerSaludo = do

    tiempo <- getZonedTime

    let hora =
            todHour
                (localTimeOfDay
                    (zonedTimeToLocalTime tiempo))

    return (saludoSegunHora hora)

-- MENU DESPLEGABLE

opcionesMenu :: [(Int, String)]

opcionesMenu =
    [ (101, "Inicio")
    , (102, "Medicamentos")
    , (103, "Horarios")
    , (104, "Alertas")
    , (105, "Historial")
    , (107, "Estadísticas")
    , (106, "Salir")
    ]

posicionBoton :: Int -> Int

posicionBoton indice =
    125 + indice * separacionBotones

colorDelBoton :: Int -> Int -> COLORREF

colorDelBoton identificador panel

    | identificador == panel =
        colorSeleccionado

    | otherwise =
        colorBoton

-- HORARIOS AM Y PM

horasDisponibles :: [String]

horasDisponibles =
    [printf "%02d" hora | hora <- [1..12 :: Int]]

minutosDisponibles :: [String]

minutosDisponibles =
    [printf "%02d" minuto | minuto <- [0..59 :: Int]]

periodosDisponibles :: [String]

periodosDisponibles = ["AM", "PM"]

convertirA24Horas
    :: String
    -> String
    -> String
    -> Maybe String

convertirA24Horas hora minuto periodo = do

    h <- readMaybe hora :: Maybe Int

    m <- readMaybe minuto :: Maybe Int

    if h < 1 || h > 12 ||
       m < 0 || m > 59 ||
       periodo `notElem` ["AM", "PM"]

        then Nothing

        else do

            let hora24 =
                    h `mod` 12 +
                    (if periodo == "PM"
                        then 12
                        else 0)

            return (printf "%02d:%02d" hora24 m)

convertirA12Horas
    :: String
    -> Maybe (String, String, String)

convertirA12Horas [h1,h2,':',m1,m2] = do

    h <- readMaybe [h1,h2] :: Maybe Int

    m <- readMaybe [m1,m2] :: Maybe Int

    if h < 0 || h > 23 || m < 0 || m > 59

        then Nothing

        else do

            let periodo =
                    if h < 12 then "AM" else "PM"

                hora12 =
                    if h `mod` 12 == 0
                        then 12
                        else h `mod` 12

            return
                ( printf "%02d" hora12
                , printf "%02d" m
                , periodo
                )

convertirA12Horas _ = Nothing

mostrarHorario12 :: String -> String

mostrarHorario12 horario =
    case convertirA12Horas horario of

        Nothing -> horario

        Just (hora, minuto, periodo) ->
            hora ++ ":" ++ minuto ++ " " ++ periodo

-- ESTADISTICAS Y PROGRESO

anguloCumplimiento :: Double -> Double

anguloCumplimiento porcentaje =
    max 0 (min 100 porcentaje) * 360 / 100

anchoBarraProgreso :: Double -> Int -> Int

anchoBarraProgreso porcentaje ancho =
    round
        (max 0 (min 100 porcentaje)
        / 100
        * fromIntegral (max 0 ancho))

formatoPorcentaje :: Double -> String

formatoPorcentaje porcentaje =
    show (round porcentaje :: Int) ++ "%"