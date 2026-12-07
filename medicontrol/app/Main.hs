{-# LANGUAGE ForeignFunctionInterface #-}

module Main where

import Graphics.Win32
import Graphics.Win32.GDI.Brush (deleteBrush)
import System.Win32.DLL (getModuleHandle)
import System.IO.Unsafe (unsafePerformIO)
import Data.Bits ((.|.), (.&.), shiftR)
import Data.Int (Int32)
import Data.Word (Word32)
import Data.IORef
import Data.Time
import Foreign.Ptr
import Foreign.C.String
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (peek, poke, peekElemOff, pokeElemOff)
import Foreign.Marshal.Alloc (alloca)
import Data.List (nub, sort)
import Data.Char (toUpper)
import Control.Monad (filterM, forM_, when)
import qualified Control.Exception as E

import Medicamentos
import Almacenamiento
import Historial
import qualified Estadisticas as Est
import qualified Diseno as D
import qualified Calendario as C
import qualified Tratamientos as T
import qualified Alertas as A
import Text.Read (readMaybe)

-- FUNCIONES NATIVAS

foreign import ccall safe "CreateWindowExW"
    crearControlWin32
        :: Word32 -> CWString -> CWString
        -> Word32 -> Int32 -> Int32
        -> Int32 -> Int32
        -> HWND -> HMENU -> HINSTANCE
        -> Ptr () -> IO HWND

foreign import ccall unsafe "SetTextColor"
    cambiarColorTexto :: HDC -> Word32 -> IO Word32

foreign import ccall unsafe "SetBkColor"
    cambiarColorFondo :: HDC -> Word32 -> IO Word32

foreign import ccall unsafe "GetDlgCtrlID"
    obtenerId :: HWND -> IO Int32

foreign import ccall safe "GetWindowTextW"
    obtenerTextoWin32
        :: HWND -> CWString -> Int32 -> IO Int32

foreign import ccall safe "SetWindowTextW"
    establecerTextoWin32
        :: HWND -> CWString -> IO Int32

foreign import ccall unsafe "SetTimer"
    iniciarTemporizador
        :: HWND -> WordPtr -> Word32
        -> Ptr () -> IO WordPtr

foreign import ccall unsafe "KillTimer"
    detenerTemporizador
        :: HWND -> WordPtr -> IO Int32

foreign import ccall safe "RedrawWindow"
    redibujarVentanaWin32
        :: HWND -> Ptr () -> Ptr ()
        -> Word32 -> IO Int32

foreign import ccall unsafe "LoadImageW"
    cargarImagenWin32
        :: HINSTANCE -> CWString -> Word32
        -> Int32 -> Int32 -> Word32
        -> IO (Ptr ())

foreign import ccall unsafe "DestroyIcon"
    liberarIconoWin32 :: Ptr () -> IO Int32

foreign import ccall safe "SetWindowPos"
    posicionarControl
        :: HWND -> HWND
        -> Int32 -> Int32 -> Int32 -> Int32
        -> Word32 -> IO Int32

enviarMensajeWin32
    :: HWND -> Word32
    -> WPARAM -> LPARAM -> IO LRESULT

enviarMensajeWin32 = sendMessage

-- ALTA RESOLUCION (DPI)

foreign import ccall unsafe "SetProcessDPIAware"
    activarDpi :: IO Int32

foreign import ccall unsafe "GetDC"
    obtenerDC :: HWND -> IO HDC

foreign import ccall unsafe "ReleaseDC"
    liberarDC :: HWND -> HDC -> IO Int32

foreign import ccall unsafe "GetDeviceCaps"
    obtenerCapacidad :: HDC -> Int32 -> IO Int32

foreign import ccall unsafe "GetSystemMetrics"
    obtenerMetrica :: Int32 -> IO Int32

foreign import ccall unsafe "GetClientRect"
    obtenerAreaCliente :: HWND -> Ptr Int32 -> IO Int32

foreign import ccall unsafe "IsWindow"
    esVentana :: HWND -> IO Int32

-- Factor de escala de la pantalla (1.0 = 96 DPI = 100%)

obtenerEscalaDpi :: IO Double

obtenerEscalaDpi = do

    contexto <- obtenerDC nullPtr

    if contexto == nullPtr
        then return 1
        else do
            dpi <- obtenerCapacidad contexto 88
            _ <- liberarDC nullPtr contexto
            return (max 1 (min 3 (fromIntegral dpi / 96)))

-- DISPOSICION ESCALABLE
--
-- Todo el contenido se disena sobre un lienzo fijo
-- (D.anchoBase x D.altoBase) y se escala al tamano real
-- de la ventana. El contenido se centra cuando la
-- proporcion de la ventana es distinta.

data Disposicion = Disposicion
    { escalaActual :: Double
    , origenX :: Double
    , origenY :: Double
    }

{-# NOINLINE disposicionActual #-}

disposicionActual :: IORef Disposicion

disposicionActual =
    unsafePerformIO (newIORef (Disposicion 1 0 0))

-- Posicion y tamano de diseno de cada control de la
-- ventana principal, para reacomodarlo al cambiar el
-- tamano de la ventana.

data Geometria = Geometria
    { gControl :: HWND
    , gIdentificador :: Int
    , gX :: Int32
    , gY :: Int32
    , gAncho :: Int32
    , gAlto :: Int32
    , gRadio :: Int32
    }

{-# NOINLINE registroControles #-}

registroControles :: IORef [Geometria]

registroControles =
    unsafePerformIO (newIORef [])

{-# NOINLINE ventanaPrincipal #-}

ventanaPrincipal :: IORef (Maybe HWND)

ventanaPrincipal =
    unsafePerformIO (newIORef Nothing)

escalarCoordenada :: Double -> Double -> Int32 -> Int32

escalarCoordenada origen escala valor =
    round (origen + fromIntegral valor * escala)

escalarLongitud :: Double -> Int32 -> Int32

escalarLongitud escala valor =
    round (fromIntegral valor * escala)

-- Rectangulo de diseno -> rectangulo en pixeles reales

rectanguloEscalado
    :: Disposicion
    -> Int32 -> Int32 -> Int32 -> Int32
    -> (Int32, Int32, Int32, Int32)

rectanguloEscalado d x y ancho alto =
    (x1, y1, max 1 (x2 - x1), max 1 (y2 - y1))

    where

        esc = escalaActual d

        x1 = escalarCoordenada (origenX d) esc x
        y1 = escalarCoordenada (origenY d) esc y

        x2 = escalarCoordenada (origenX d) esc (x + ancho)
        y2 = escalarCoordenada (origenY d) esc (y + alto)

registrarControl :: Geometria -> IO ()

registrarControl g =
    modifyIORef' registroControles $ \lista ->
        g : filter (\h -> gControl h /= gControl g) lista

registrarSiPrincipal :: HWND -> Geometria -> IO ()

registrarSiPrincipal padre g = do

    principal <- readIORef ventanaPrincipal

    when (principal == Just padre) $
        registrarControl g

colocarControl :: Geometria -> IO ()

colocarControl g = do

    d <- readIORef disposicionActual

    let (x, y, ancho, alto) =
            rectanguloEscalado d
                (gX g) (gY g) (gAncho g) (gAlto g)

    _ <- posicionarControl
        (gControl g) nullPtr
        x y ancho alto 0x0014

    when (gRadio g > 0) $
        D.redondearControl
            (gControl g) ancho alto
            (escalarLongitud (escalaActual d) (gRadio g))

-- Usa una disposicion distinta solo durante una accion
-- (por ejemplo, para la ventana de recordatorio)

conDisposicion :: Disposicion -> IO a -> IO a

conDisposicion nueva accion = do

    anterior <- readIORef disposicionActual

    writeIORef disposicionActual nueva

    accion `E.finally`
        writeIORef disposicionActual anterior

-- Recalcula la escala segun el tamano del area de trabajo
-- y reacomoda todos los controles, fuentes y el logo.

reajustarInterfaz
    :: HWND -> IORef Aplicacion
    -> Int32 -> Int32 -> IO ()

reajustarInterfaz ventana datos ancho alto = do

    antes <- readIORef disposicionActual

    let esc = max 0.5 (min
                (fromIntegral ancho / D.anchoBase)
                (fromIntegral alto / D.altoBase))

        nueva = Disposicion
            { escalaActual = esc
            , origenX =
                (fromIntegral ancho - D.anchoBase * esc) / 2
            , origenY =
                (fromIntegral alto - D.altoBase * esc) / 2
            }

        cambioEscala =
            abs (esc - escalaActual antes) > 0.001

    writeIORef disposicionActual nueva

    _ <- enviarMensajeWin32 ventana 0x000B 0 0

    when cambioEscala $ do
        reconstruirFuentes esc
        recargarLogo datos esc

    registro <- readIORef registroControles

    vivos <- filterM
        (\g -> (/= 0) <$> esVentana (gControl g))
        registro

    writeIORef registroControles vivos

    mapM_ colocarControl vivos

    when cambioEscala $
        forM_ vivos $ \g ->
            aplicarEstiloFuente
                (gControl g) (gIdentificador g)

    _ <- enviarMensajeWin32 ventana 0x000B 1 0

    redibujarInterfaz ventana

ajustarAlAreaCliente :: HWND -> IORef Aplicacion -> IO ()

ajustarAlAreaCliente ventana datos =
    allocaArray 4 $ \rect -> do

        _ <- obtenerAreaCliente ventana rect

        izquierda <- peekElemOff rect 0
        arriba <- peekElemOff rect 1
        derecha <- peekElemOff rect 2
        abajo <- peekElemOff rect 3

        when (derecha > izquierda && abajo > arriba) $
            reajustarInterfaz ventana datos
                (derecha - izquierda)
                (abajo - arriba)

-- El logo se vuelve a cargar al tamano exacto que se
-- dibuja, para que siempre se vea nitido.

recargarLogo :: IORef Aplicacion -> Double -> IO ()

recargarLogo datos esc = do

    let lado = max 48 (min 256
            (round (fromIntegral D.tamanoLogo * esc)))
            :: Int32

    nuevo <- cargarIcono lado lado

    when (nuevo /= nullPtr) $ do

        actual <- readIORef datos

        registro <- readIORef registroControles

        forM_ [g | g <- registro
                 , gIdentificador g == 601] $ \g ->
            enviarMensajeWin32
                (gControl g) 0x0170
                (fromIntegral (ptrToIntPtr nuevo)) 0

        modifyIORef' datos $ \a ->
            a { iconoAplicacion = nuevo }

        when (iconoAplicacion actual /= nullPtr) $ do

            _ <- liberarIconoWin32 (iconoAplicacion actual)

            return ()

-- Calendario (modulo Calendario) con posicion escalada

crearCalendarioEscalado
    :: HWND -> HINSTANCE -> Int
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearCalendarioEscalado ventana instancia
    identificador x y ancho alto = do

    d <- readIORef disposicionActual

    let (px, py, pancho, palto) =
            rectanguloEscalado d x y ancho alto

    control <- C.crearCalendario ventana instancia
        (fromIntegral identificador)
        (fromIntegral px)
        (fromIntegral py)
        (fromIntegral pancho)
        (fromIntegral palto)

    registrarSiPrincipal ventana
        (Geometria control identificador
            x y ancho alto 0)

    return control

-- BARRA DE TITULO CON LOS COLORES DE LA APLICACION
-- (Windows 11; en versiones anteriores simplemente no se aplica)

foreign import ccall unsafe "DwmSetWindowAttribute"
    atributoDwm
        :: HWND -> Word32 -> Ptr Word32 -> Word32
        -> IO Int32

colorearBarraTitulo :: HWND -> IO ()

colorearBarraTitulo ventana =

    forM_ [ (35, D.colorLila)
          , (36, D.colorTexto)
          , (34, D.colorBorde)
          ] $ \(atributo, color) ->

        alloca $ \valor -> do

            poke valor (fromIntegral color :: Word32)

            _ <- atributoDwm ventana atributo valor 4

            return ()

{-# NOINLINE iconosVentana #-}

iconosVentana :: IORef (Ptr (), Ptr ())

iconosVentana =
    unsafePerformIO (newIORef (nullPtr, nullPtr))

-- DIALOGOS (mensajes y confirmaciones) CON EL MISMO
-- ESTILO DE LA APLICACION

foreign import ccall unsafe "EnableWindow"
    habilitarVentana :: HWND -> Int32 -> IO Int32

foreign import ccall unsafe "GetWindowRect"
    obtenerRectanguloVentana
        :: HWND -> Ptr Int32 -> IO Int32

-- Devuelve el identificador del boton que se presiono
-- (0 si se cerro la ventana con la X).

mostrarDialogo
    :: HWND -> String -> String
    -> [(Int, String)] -> IO Int

mostrarDialogo padre titulo texto botones = do

    instancia <- getModuleHandle Nothing

    disposicion <- readIORef disposicionActual

    (iconoP, iconoG) <- readIORef iconosVentana

    resultado <- newIORef (0 :: Int)

    fondoD <- createSolidBrush D.colorFondo
    fondoB <- createSolidBrush D.colorBoton

    let esc = max 0.8 (escalaActual disposicion)

        lineas = max 1 (sum
            [ max 1
                ((length (filter (/= '\r') l) + 45) `div` 46)
            | l <- lines texto ])

        altoTexto = lineas * 24 + 8 :: Int
        anchoCliente = 480 :: Int
        yBotones = 28 + altoTexto + 22
        altoCliente = yBotones + 42 + 26

        total = length botones
        anchoBoton = if total == 1 then 170 else 140 :: Int
        espacio = 20 :: Int
        anchoFila = total * anchoBoton + (total - 1) * espacio
        inicioX = (anchoCliente - anchoFila) `div` 2

        px :: Int -> Int32
        px v = round (fromIntegral v * esc)

    marcoX <- obtenerMetrica 7
    marcoY <- obtenerMetrica 8
    barra <- obtenerMetrica 4

    (izq, arr, der, aba) <- allocaArray 4 $ \r -> do

        _ <- obtenerRectanguloVentana padre r

        a <- peekElemOff r 0
        b <- peekElemOff r 1
        c <- peekElemOff r 2
        d <- peekElemOff r 3

        return (a, b, c, d)

    let anchoExt = px anchoCliente + 2 * marcoX
        altoExt = px altoCliente + barra + 2 * marcoY

        xPos = max 0 (izq + (der - izq - anchoExt) `div` 2)
        yPos = max 0 (arr + (aba - arr - altoExt) `div` 2)

        procedimiento dlg mensaje wParam lParam

            | mensaje == 0x0138 || mensaje == 0x0133 = do

                let contexto =
                        intPtrToPtr (fromIntegral wParam)

                    control =
                        intPtrToPtr (fromIntegral lParam)

                ident <- obtenerId control

                let (color, brocha)

                        | ident == 201 || ident == 202 =
                            (D.colorBoton, fondoB)

                        | otherwise =
                            (D.colorFondo, fondoD)

                _ <- cambiarColorTexto contexto D.colorTexto
                _ <- cambiarColorFondo contexto color

                return (fromIntegral (ptrToIntPtr brocha))

            | mensaje == wM_COMMAND = do

                writeIORef resultado
                    (fromIntegral (wParam .&. 0xFFFF))

                destroyWindow dlg

                return 0

            | mensaje == 0x0100 &&
              fromIntegral wParam == (13 :: Int) = do

                writeIORef resultado (fst (head botones))

                destroyWindow dlg

                return 0

            | mensaje == 0x0100 &&
              fromIntegral wParam == (27 :: Int) = do

                writeIORef resultado (fst (last botones))

                destroyWindow dlg

                return 0

            | otherwise =
                defWindowProc (Just dlg) mensaje wParam lParam

    _ <- habilitarVentana padre 0

    (do

        dlg <- createWindow
            (mkClassName "MediControlDialogo")
            titulo
            0x00C80000
            (Just (fromIntegral xPos))
            (Just (fromIntegral yPos))
            (Just (fromIntegral anchoExt))
            (Just (fromIntegral altoExt))
            (Just padre) Nothing instancia procedimiento

        establecerIconos dlg iconoP iconoG

        colorearBarraTitulo dlg

        conDisposicion (Disposicion esc 0 0) $ do

            _ <- crearEtiqueta dlg instancia texto
                30 28 420 (fromIntegral altoTexto)

            forM_ (zip [0..] botones) $
                \(i, (ident, rotulo)) ->
                    crearBoton dlg instancia rotulo ident
                        (fromIntegral
                            (inicioX + i * (anchoBoton + espacio)))
                        (fromIntegral yBotones)
                        (fromIntegral anchoBoton)
                        42

        _ <- showWindow dlg sW_SHOWNORMAL

        updateWindow dlg

        allocaMessage $ \mensajeWin ->

            let ciclo = do

                    viva <- esVentana dlg

                    when (viva /= 0) $ do

                        continuar <-
                            getMessage mensajeWin Nothing

                        if continuar

                            then do
                                _ <- translateMessage mensajeWin
                                _ <- dispatchMessage mensajeWin
                                ciclo

                            else postQuitMessage 0

            in ciclo)

        `E.finally` (do

            _ <- habilitarVentana padre 1

            deleteBrush fondoD
            deleteBrush fondoB)

    readIORef resultado

-- RECUADRO CON MARCO REDONDEADO COMPLETO
-- (un marco lila detras y el control un poco mas adentro,
-- asi la esquina nunca se corta)

crearControlEnmarcado
    :: HWND -> HINSTANCE -> String -> String
    -> Word32 -> Int
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO (HWND, HWND)

crearControlEnmarcado padre instancia clase texto
    estilo identificador x y ancho alto = do

    borde <- crearControl padre instancia
        "STATIC" "" 0x50000000
        702 x y ancho alto

    redondearYRegistrar padre borde 702
        x y ancho alto D.radioCampos

    control <- crearControl padre instancia
        clase texto estilo identificador
        (x + 3) (y + 3) (ancho - 6) (alto - 6)

    redondearYRegistrar padre control identificador
        (x + 3) (y + 3) (ancho - 6) (alto - 6)
        (D.radioCampos - 6)

    when (clase == "EDIT") $ do

        _ <- enviarMensajeWin32
            control 0x00D3 3 0x000C000C

        return ()

    return (borde, control)

-- CONTROL DE HORARIOS: UN GRUPO POR MEDICAMENTO

agruparPorMedicamento
    :: [T.TomaProgramada] -> [[T.TomaProgramada]]

agruparPorMedicamento tomas =

    [ tomasDelTratamiento identificador tomas
    | identificador <-
        sort (nub (map T.tratamientoToma tomas))
    ]

filasDeGrupo
    :: Int -> [T.TomaProgramada]
    -> [(String, Maybe T.TomaProgramada)]

filasDeGrupo _ [] = []

filasDeGrupo indice grupo@(primera:_) =

    [(" ", Nothing) | indice > 0]

    ++ [(encabezado, Nothing)]

    ++ [(lineaDeToma t, Just t) | t <- grupo]

    where

        tomadas = length (T.tomasConfirmadas grupo)

        encabezado =
            "●  "
            ++ map toUpper (T.medicamentoToma primera)
            ++ "  ·  " ++ T.cantidadToma primera
            ++ "  ·  " ++ show tomadas
            ++ " de " ++ show (length grupo)
            ++ " tomadas"

lineaDeToma :: T.TomaProgramada -> String

lineaDeToma t =

    "        "
    ++ T.mostrarFechaHora (T.fechaHoraProgramada t)
    ++ "   —   "
    ++ T.mostrarEstado (T.estadoToma t)

-- COLORES

rosaClaro, rosaBoton, rosaOscuro :: COLORREF

rosaClaro = D.colorFondo
rosaBoton = D.colorBoton
rosaOscuro = D.colorTexto

lilaPastel, verdePastel :: COLORREF

lilaPastel = D.colorLila
verdePastel = D.colorVerde

-- FUENTES

data Fuentes = Fuentes
    { fuenteNormal :: HFONT
    , fuenteTitulo :: HFONT
    , fuenteContador :: HFONT
    , fuenteBienvenida :: HFONT
    , fuenteTarjeta :: HFONT
    }

{-# NOINLINE fuentesInterfaz #-}

fuentesInterfaz :: IORef (Maybe Fuentes)

fuentesInterfaz =
    unsafePerformIO (newIORef Nothing)

crearJuegoFuentes :: Double -> IO Fuentes

crearJuegoFuentes esc = do

    let tam :: Int -> Int
        tam base = max 9 (round (fromIntegral base * esc))

    normal <- D.crearFuente (tam 17) False
    titulo <- D.crearFuente (tam 24) True
    contador <- D.crearFuente (tam 23) True
    bienvenida <- D.crearFuente (tam 42) True
    tarjeta <- D.crearFuente (tam 30) True

    return (Fuentes normal titulo
        contador bienvenida tarjeta)

eliminarJuegoFuentes :: Fuentes -> IO ()

eliminarJuegoFuentes fuentes =
    mapM_ D.eliminarFuente
        [ fuenteNormal fuentes
        , fuenteTitulo fuentes
        , fuenteContador fuentes
        , fuenteBienvenida fuentes
        , fuenteTarjeta fuentes
        ]

inicializarFuentes :: Double -> IO ()

inicializarFuentes esc = do

    fuentes <- crearJuegoFuentes esc

    writeIORef fuentesInterfaz (Just fuentes)

-- Cambia las fuentes a la nueva escala (la aplicacion de
-- la fuente a cada control la hace reajustarInterfaz).

reconstruirFuentes :: Double -> IO ()

reconstruirFuentes esc = do

    anteriores <- readIORef fuentesInterfaz

    nuevas <- crearJuegoFuentes esc

    writeIORef fuentesInterfaz (Just nuevas)

    registro <- readIORef registroControles

    forM_ registro $ \g ->
        aplicarEstiloFuente
            (gControl g) (gIdentificador g)

    case anteriores of
        Nothing -> return ()
        Just f -> eliminarJuegoFuentes f

liberarFuentes :: IO ()

liberarFuentes = do

    actuales <- readIORef fuentesInterfaz

    case actuales of

        Nothing -> return ()

        Just fuentes ->
            mapM_ D.eliminarFuente
                [ fuenteNormal fuentes
                , fuenteTitulo fuentes
                , fuenteContador fuentes
                , fuenteBienvenida fuentes
                , fuenteTarjeta fuentes
                ]

    writeIORef fuentesInterfaz Nothing

aplicarEstiloFuente :: HWND -> Int -> IO ()

aplicarEstiloFuente control identificador = do

    actuales <- readIORef fuentesInterfaz

    case actuales of

        Nothing -> return ()

        Just fuentes -> do

            let fuente

                    | identificador == 501 =
                        fuenteTitulo fuentes

                    | identificador == 502 =
                        fuenteContador fuentes

                    | identificador == 503 =
                        fuenteBienvenida fuentes

                    | identificador >= 431 &&
                      identificador <= 433 =
                        fuenteTarjeta fuentes

                    | identificador >= 411 &&
                      identificador <= 413 =
                        fuenteContador fuentes

                    | otherwise =
                        fuenteNormal fuentes

            when (fuente /= nullPtr) $
                D.aplicarFuente control fuente

-- FORMULARIO

data Formulario = Formulario
    { campoNombre :: HWND
    , campoDosis :: HWND
    , campoFecha :: HWND
    , campoHora :: HWND
    , campoMinuto :: HWND
    , campoPeriodo :: HWND
    , campoFrecuencia :: HWND
    , campoDuracion :: HWND
    , campoLista :: HWND
    , botonGuardar :: HWND
    , botonCancelar :: HWND
    , tituloFormulario :: HWND
    }

-- ESTADO DE LA APLICACION

data Aplicacion = Aplicacion
    { registros :: [Medicamento]
    , historial :: [RegistroHistorial]
    , controles :: [HWND]
    , formulario :: Maybe Formulario
    , alertados :: [Medicamento]
    , panelActual :: Int
    , tomasVisibles :: [T.TomaProgramada]
    , filtroHorarios :: Maybe Day
    , recordatorios :: [A.Recordatorio]
    , errorAlertas :: Bool
    , alertaAbierta :: Bool
    , indiceEdicion :: Maybe Int
    , iconoAplicacion :: Ptr ()
    , botonesMenu :: [HWND]
    , menuAbierto :: Bool
    , iconoPequeno :: Ptr ()
    , iconoGrande :: Ptr ()
    , filasHorarios :: [Maybe T.TomaProgramada]
    }

-- FUNCION PRINCIPAL

main :: IO ()

main = do

    _ <- activarDpi

    resultado <- E.try cargarDatosCompletos
        :: IO (Either E.IOException DatosGuardados)

    case resultado of

        Left _ -> do

            _ <- messageBox Nothing
                "No se pudieron recuperar los datos."
                "MediControl - Error"
                mB_OK

            return ()

        Right datosGuardados ->
            iniciarAplicacion datosGuardados

-- ICONO

cargarIcono :: Int32 -> Int32 -> IO (Ptr ())

cargarIcono ancho alto = do

    ruta <- D.obtenerRutaIcono

    icono <- withCWString ruta $ \archivo ->
        cargarImagenWin32
            nullPtr archivo 1 ancho alto 0x0010

    return icono

establecerIcono :: HWND -> Ptr () -> IO ()

establecerIcono ventana icono = do

    when (icono /= nullPtr) $ do

        _ <- enviarMensajeWin32 ventana
            0x0080 0
            (fromIntegral (ptrToIntPtr icono))

        _ <- enviarMensajeWin32 ventana
            0x0080 1
            (fromIntegral (ptrToIntPtr icono))

        return ()

establecerIconos :: HWND -> Ptr () -> Ptr () -> IO ()

establecerIconos ventana pequeno grande = do

    when (pequeno /= nullPtr) $ do

        _ <- enviarMensajeWin32 ventana
            0x0080 0
            (fromIntegral (ptrToIntPtr pequeno))

        return ()

    when (grande /= nullPtr) $ do

        _ <- enviarMensajeWin32 ventana
            0x0080 1
            (fromIntegral (ptrToIntPtr grande))

        return ()

-- INICIAR APLICACION

iniciarAplicacion :: DatosGuardados -> IO ()

iniciarAplicacion datosGuardados = do

    instancia <- getModuleHandle Nothing

    factorDpi <- obtenerEscalaDpi

    writeIORef disposicionActual
        (Disposicion factorDpi 0 0)

    inicializarFuentes factorDpi

    fondo <- createSolidBrush rosaClaro
    fondoBoton <- createSolidBrush rosaBoton
    fondoLila <- createSolidBrush lilaPastel
    fondoVerde <- createSolidBrush verdePastel

    fondoSeleccionado <-
        createSolidBrush D.colorSeleccionado

    fondoPendiente <-
        createSolidBrush D.colorPendiente

    fondoCampo <-
        createSolidBrush D.colorCampo

    let ladoLogo = max 48 (min 256
            (round (fromIntegral D.tamanoLogo * factorDpi)))
            :: Int32

    icono <- cargarIcono ladoLogo ladoLogo

    -- iconos de la barra de titulo y de la barra de tareas
    -- (tamano exacto del sistema para que se vean nitidos)

    ladoPequeno <- obtenerMetrica 49
    ladoGrande <- obtenerMetrica 11

    iconoChico <- cargarIcono ladoPequeno ladoPequeno
    iconoAlto <- cargarIcono ladoGrande ladoGrande

    pantallaAncho <- obtenerMetrica 0
    pantallaAlto <- obtenerMetrica 1

    let anchoInicial = min
            (round (fromIntegral D.anchoVentana * factorDpi))
            (round (fromIntegral pantallaAncho * 0.94 :: Double))
            :: Int32

        altoInicial = min
            (round (fromIntegral D.altoVentana * factorDpi))
            (round (fromIntegral pantallaAlto * 0.90 :: Double))
            :: Int32

    datos <- newIORef
        (Aplicacion
            { registros =
                medicamentosGuardados datosGuardados

            , historial =
                historialGuardado datosGuardados

            , controles = []
            , formulario = Nothing
            , alertados = []
            , panelActual = 0
            , tomasVisibles = []
            , filtroHorarios = Nothing
            , recordatorios = []
            , errorAlertas = False
            , alertaAbierta = False
            , indiceEdicion = Nothing
            , iconoAplicacion = icono
            , botonesMenu = []
            , menuAbierto = False
            , iconoPequeno = iconoChico
            , iconoGrande = iconoAlto
            , filasHorarios = []
            })

    let clase = mkClassName "MediControlWindow"

    _ <- registerClass
        ( cS_HREDRAW .|. cS_VREDRAW
        , instancia
        , Nothing
        , Nothing
        , Just fondo
        , Nothing
        , clase
        )

    _ <- registerClass
        ( cS_HREDRAW .|. cS_VREDRAW
        , instancia, Nothing, Nothing, Just fondo, Nothing
        , mkClassName "MediControlAlerta"
        )

    _ <- registerClass
        ( cS_HREDRAW .|. cS_VREDRAW
        , instancia, Nothing, Nothing, Just fondo, Nothing
        , mkClassName "MediControlDialogo"
        )

    writeIORef iconosVentana (iconoChico, iconoAlto)

    ventana <- createWindow
        clase
        "MediControl - Version 1.0"
        (wS_OVERLAPPEDWINDOW .|. 0x02000000)
        Nothing
        Nothing
        (Just (fromIntegral anchoInicial))
        (Just (fromIntegral altoInicial))
        Nothing
        Nothing
        instancia
        (procedimientoVentana
            instancia
            fondo
            fondoBoton
            fondoLila
            fondoVerde
            fondoSeleccionado
            fondoPendiente
            fondoCampo
            datos)

    writeIORef ventanaPrincipal (Just ventana)

    establecerIconos ventana iconoChico iconoAlto

    colorearBarraTitulo ventana

    ajustarAlAreaCliente ventana datos

    mostrarBienvenida ventana instancia datos

    _ <- showWindow ventana sW_SHOWNORMAL

    updateWindow ventana

    temporizador <-
        iniciarTemporizador ventana 1 10000 nullPtr

    when (temporizador == 0) $
        mostrarMensaje ventana
            "No se pudo activar el temporizador."

    allocaMessage $ \mensaje ->

        let ciclo = do

                continuar <- getMessage mensaje Nothing

                when continuar $ do

                    _ <- translateMessage mensaje
                    _ <- dispatchMessage mensaje

                    ciclo

        in ciclo

    liberarFuentes

    mapM_ deleteBrush
        [ fondoBoton
        , fondoLila
        , fondoVerde
        , fondoSeleccionado
        , fondoPendiente
        , fondoCampo
        ]

    final <- readIORef datos

    forM_ [iconoAplicacion final, iconoChico, iconoAlto] $
        \ic -> when (ic /= nullPtr) $ do

            _ <- liberarIconoWin32 ic

            return ()

-- CREAR CONTROLES

crearControl
    :: HWND -> HINSTANCE -> String -> String
    -> Word32 -> Int
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearControl padre instancia clase texto
    estilo identificador x y ancho alto =

    withCWString clase $ \c ->
        withCWString texto $ \t -> do

            d <- readIORef disposicionActual

            let (px, py, pancho, palto) =
                    rectanguloEscalado d x y ancho alto

            control <- crearControlWin32
                0 c t
                (estilo .|. 0x04000000)
                px py pancho palto
                padre
                (intPtrToPtr
                    (fromIntegral identificador))
                instancia
                nullPtr

            if control == nullPtr

                then ioError
                    (userError "No se pudo crear un control")

                else do

                    aplicarEstiloFuente
                        control identificador

                    let radio =
                            radioDelControl
                                clase identificador

                    when (radio > 0) $
                        D.redondearControl
                            control pancho palto
                            (escalarLongitud
                                (escalaActual d) radio)

                    registrarSiPrincipal padre
                        (Geometria control identificador
                            x y ancho alto radio)

                    return control

-- BORDES REDONDEADOS SEGUN EL TIPO DE CONTROL

radioDelControl :: String -> Int -> Int32

radioDelControl clase identificador

    | identificador == 100 ||
      (identificador >= 101 && identificador <= 108) ||
      (identificador >= 201 && identificador <= 210) =
        D.radioBotones

    | identificador >= 411 && identificador <= 413 =
        D.radioTarjetas

    | identificador >= 401 && identificador <= 405 =
        D.radioProgreso

    | clase == "EDIT" || clase == "LISTBOX" =
        D.radioCampos

    | otherwise = 0

-- BOTONES Y ETIQUETAS

crearBoton
    :: HWND -> HINSTANCE -> String -> Int
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearBoton padre instancia texto identificador =
    crearControl padre instancia
        "STATIC" texto 0x50000301 identificador

crearEtiqueta
    :: HWND -> HINSTANCE -> String
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearEtiqueta padre instancia texto =
    crearControl padre instancia
        "STATIC" texto 0x50000000 0

crearTitulo
    :: HWND -> HINSTANCE -> String
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearTitulo padre instancia texto =
    crearControl padre instancia
        "STATIC" texto 0x50000000 501

crearContador
    :: HWND -> HINSTANCE -> String
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearContador padre instancia texto =
    crearControl padre instancia
        "STATIC" texto 0x50000000 502

crearCentrado
    :: HWND -> HINSTANCE -> String -> Int
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO HWND

crearCentrado padre instancia texto identificador =
    crearControl padre instancia
        "STATIC" texto 0x50000201 identificador

-- CAMPOS REDONDEADOS CON CONTORNO ROSA

crearCampo
    :: HWND -> HINSTANCE
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO (HWND, HWND)

crearCampo padre instancia x y ancho alto = do

    borde <- crearControl padre instancia
        "STATIC" "" 0x50000000
        702 x y ancho alto

    redondearYRegistrar padre borde 702
        x y ancho alto alto

    campo <- crearControl padre instancia
        "EDIT" "" 0x50010080
        701
        (x + 2)
        (y + 2)
        (ancho - 4)
        (alto - 4)

    redondearYRegistrar padre campo 701
        (x + 2) (y + 2) (ancho - 4) (alto - 4)
        (alto - 4)

    _ <- enviarMensajeWin32
        campo 0x00D3 3 0x000C000C

    _ <- posicionarControl
        campo nullPtr
        0 0 0 0 0x0013

    return (borde, campo)

redondearYRegistrar
    :: HWND -> HWND -> Int
    -> Int32 -> Int32 -> Int32 -> Int32 -> Int32
    -> IO ()

redondearYRegistrar padre control identificador
    x y ancho alto radio = do

    d <- readIORef disposicionActual

    let (_, _, pancho, palto) =
            rectanguloEscalado d x y ancho alto

    D.redondearControl
        control pancho palto
        (escalarLongitud (escalaActual d) radio)

    registrarSiPrincipal padre
        (Geometria control identificador
            x y ancho alto radio)

-- SELECTORES DE HORA

crearSelector
    :: HWND -> HINSTANCE -> Int
    -> [String]
    -> Int32 -> Int32 -> Int32
    -> IO HWND

crearSelector ventana instancia identificador
    opciones x y ancho = do

    selector <- crearControl
        ventana instancia
        "COMBOBOX" ""
        0x50210003
        identificador
        x y ancho 230

    forM_ opciones $ \opcion ->

        withCWString opcion $ \cadena -> do

            _ <- enviarMensajeWin32
                selector 0x0143 0
                (fromIntegral (ptrToIntPtr cadena))

            return ()

    seleccionarIndice selector 0

    return selector

seleccionarIndice :: HWND -> Int -> IO ()

seleccionarIndice selector indice = do

    _ <- enviarMensajeWin32
        selector 0x014E
        (fromIntegral indice) 0

    return ()

leerSelector :: HWND -> IO String

leerSelector selector = do

    indice <- enviarMensajeWin32
        selector 0x0147 0 0

    if indice < 0

        then return ""

        else allocaArray 64 $ \buffer -> do

            resultado <- enviarMensajeWin32
                selector 0x0148
                (fromIntegral indice)
                (fromIntegral (ptrToIntPtr buffer))

            if resultado < 0
                then return ""
                else peekCWString buffer

seleccionarValor
    :: HWND -> [String] -> String -> IO ()

seleccionarValor selector opciones valor =

    case lookup valor (zip opciones [0..]) of

        Nothing -> seleccionarIndice selector 0

        Just indice ->
            seleccionarIndice selector indice

-- PANTALLA DE BIENVENIDA

mostrarBienvenida
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()

mostrarBienvenida ventana instancia datos = do

    limpiarPanel datos

    actual <- readIORef datos

    saludo <- D.obtenerSaludo

    imagen <- crearControl ventana instancia
        "STATIC" "" 0x50000243
        601 430 22 170 170

    when (iconoAplicacion actual /= nullPtr) $ do

        _ <- enviarMensajeWin32
            imagen 0x0170
            (fromIntegral
                (ptrToIntPtr (iconoAplicacion actual)))
            0

        return ()

    etiquetaSaludo <- crearCentrado
        ventana instancia saludo
        501 160 205 710 40

    bienvenida <- crearCentrado
        ventana instancia "BIENVENIDO"
        503 160 250 710 65

    nombreApp <- crearCentrado
        ventana instancia "MediControl"
        501 160 318 710 45

    descripcion <- crearCentrado
        ventana instancia D.descripcionSistema
        0 160 370 710 35

    ingresar <- crearBoton
        ventana instancia "Ingresar"
        100 375 430 280 60

    version <- crearCentrado
        ventana instancia D.versionSistema
        0 160 520 710 30

    modifyIORef' datos $ \a ->

        a { controles =
                [ imagen
                , etiquetaSaludo
                , bienvenida
                , nombreApp
                , descripcion
                , ingresar
                , version
                ]

          , panelActual = 0
          }

    redibujarInterfaz ventana

-- MENU DESPLEGABLE

alternarMenu :: HWND -> IORef Aplicacion -> IO ()

alternarMenu ventana datos = do

    actual <- readIORef datos

    let abrir = not (menuAbierto actual)

    forM_ (botonesMenu actual) $ \boton -> do

        _ <- showWindow boton
            (if abrir
                then sW_SHOWNORMAL
                else sW_HIDE)

        return ()

    modifyIORef' datos $ \a ->
        a { menuAbierto = abrir }

    redibujarInterfaz ventana

cerrarMenu :: HWND -> IORef Aplicacion -> IO ()

cerrarMenu ventana datos = do

    actual <- readIORef datos

    when (menuAbierto actual) $
        alternarMenu ventana datos

-- INGRESAR AL SISTEMA

ingresarSistema
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()

ingresarSistema ventana instancia datos = do

    actual <- readIORef datos

    when (panelActual actual == 0) $ do

        limpiarPanel datos

        _ <- crearBoton ventana instancia
            "☰ Menú"
            108 25 20 200 45

        _ <- crearTitulo ventana instancia
            "MEDICONTROL"
            25 75 220 35

        botones <- mapM

            (\(posicion, (identificador, texto)) ->
                crearBoton ventana instancia
                    texto identificador
                    25
                    (fromIntegral
                        (D.posicionBoton posicion))
                    200 45)

            (zip [0..] D.opcionesMenu)

        forM_ botones $ \boton -> do

            _ <- showWindow boton sW_HIDE

            return ()

        modifyIORef' datos $ \a ->

            a { botonesMenu = botones
              , menuAbierto = False
              }

        _ <- crearEtiqueta ventana instancia
            D.versionSistema
            25 570 200 30

        mostrarInicio ventana instancia datos

-- TARJETAS CON NUMEROS SEPARADOS

crearTarjeta
    :: HWND -> HINSTANCE -> String -> Int
    -> Int -> Int32 -> Int32 -> IO [HWND]

crearTarjeta ventana instancia texto cantidad
    identificador x y = do

    fondo <- crearControl ventana instancia
        "STATIC" "" 0x50000000
        identificador x y 200 100

    etiqueta <- crearCentrado
        ventana instancia texto
        (identificador + 10)
        (x + 10) (y + 12) 180 30

    numero <- crearCentrado
        ventana instancia (show cantidad)
        (identificador + 20)
        (x + 10) (y + 45) 180 40

    _ <- posicionarControl
        etiqueta nullPtr 0 0 0 0 0x0013

    _ <- posicionarControl
        numero nullPtr 0 0 0 0 0x0013

    return [etiqueta, numero, fondo]

-- BARRA DE PROGRESO

crearBarraProgreso
    :: HWND -> HINSTANCE -> Double
    -> Int32 -> Int32 -> Int32 -> Int32
    -> IO [HWND]

crearBarraProgreso ventana instancia porcentaje
    x y anchoTotal alto = do

    let anchoVerde =
            fromIntegral
                (D.anchoBarraProgreso
                    porcentaje
                    (fromIntegral anchoTotal))

    fondo <- crearControl ventana instancia
        "STATIC" "" 0x50000000
        404 x y anchoTotal alto

    if anchoVerde <= 0

        then return [fondo]

        else do

            verde <- crearControl ventana instancia
                "STATIC" "" 0x50000000
                405 x y anchoVerde alto

            _ <- posicionarControl
                verde nullPtr 0 0 0 0 0x0013

            return [verde, fondo]

-- FUNCIONES GENERALES

redibujarInterfaz :: HWND -> IO ()

redibujarInterfaz ventana = do

    _ <- redibujarVentanaWin32
        ventana nullPtr nullPtr 0x0085

    return ()

leerTexto :: HWND -> IO String

leerTexto control =
    allocaArray 512 $ \buffer -> do

        _ <- obtenerTextoWin32 control buffer 512

        peekCWString buffer

ponerTexto :: HWND -> String -> IO ()

ponerTexto control texto =
    withCWString texto $ \cadena -> do

        _ <- establecerTextoWin32 control cadena

        return ()

mostrarMensaje :: HWND -> String -> IO ()

mostrarMensaje ventana texto = do

    _ <- mostrarDialogo ventana "MediControl" texto
        [(201, "Aceptar")]

    return ()

confirmarEliminacion :: HWND -> String -> IO Bool

confirmarEliminacion ventana texto = do

    respuesta <- mostrarDialogo ventana
        "MediControl - Confirmar eliminación" texto
        [(201, "Sí"), (202, "No")]

    return (respuesta == 201)

obtenerHoraActual :: IO String

obtenerHoraActual = do

    tiempo <- getZonedTime

    return (formatTime defaultTimeLocale "%H:%M" tiempo)

limpiarPanel :: IORef Aplicacion -> IO ()

limpiarPanel datos = do

    actual <- readIORef datos

    writeIORef datos
        actual
            { controles = []
            , formulario = Nothing
            , indiceEdicion = Nothing
            }

    mapM_ destroyWindow (controles actual)

    modifyIORef' registroControles $
        filter (\g -> gControl g `notElem` controles actual)

-- GUARDAR DATOS

guardarCambios
    :: HWND -> IORef Aplicacion
    -> [Medicamento]
    -> [RegistroHistorial]
    -> IO Bool

guardarCambios ventana datos nuevaLista nuevoHistorial = do

    resultado <- E.try
        (guardarDatosCompletos nuevaLista nuevoHistorial)
        :: IO (Either E.IOException ())

    case resultado of

        Left _ -> do

            mostrarMensaje ventana
                "No se pudieron guardar los cambios."

            return False

        Right () -> do

            modifyIORef' datos $ \a ->

                a { registros = nuevaLista
                  , historial = nuevoHistorial
                  , alertados =
                        filter (`elem` nuevaLista)
                            (alertados a)
                  }

            return True

-- PANTALLA PRINCIPAL

mostrarInicio
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()

mostrarInicio ventana instancia datos = do

    limpiarPanel datos

    actual <- readIORef datos

    let lista = registros actual

        registrados = length lista

        tomados =
            length (medicamentosTomados lista)

        pendientes =
            length (medicamentosPendientes lista)

        porcentaje =
            porcentajeCumplimiento lista

        textoPorcentaje =
            if null lista
                then "Sin medicamentos registrados"
                else D.formatoPorcentaje porcentaje

    titulo <- crearTitulo ventana instancia
        "BIENVENIDO a MediControl"
        270 35 700 40

    subtitulo <- crearEtiqueta ventana instancia
        D.descripcionSistema
        270 85 700 30

    tarjetaTotal <- crearTarjeta
        ventana instancia
        "REGISTRADOS" registrados
        411 270 140

    tarjetaTomados <- crearTarjeta
        ventana instancia
        "TOMADOS" tomados
        412 500 140

    tarjetaPendientes <- crearTarjeta
        ventana instancia
        "PENDIENTES" pendientes
        413 730 140

    tituloCumplimiento <- crearTitulo
        ventana instancia
        "CUMPLIMIENTO DE MEDICAMENTOS"
        270 280 700 35

    cumplimiento <- crearContador
        ventana instancia textoPorcentaje
        270 325 660 40

    barras <- crearBarraProgreso
        ventana instancia porcentaje
        270 375 660 30

    resumen <- crearEtiqueta ventana instancia
        (show tomados ++
            " medicamento(s) tomado(s) de " ++
            show registrados ++ " registrados")
        270 420 660 30

    totalHistorial <- crearEtiqueta ventana instancia
        ("Tomas registradas en historial: " ++
            show (totalTomas (historial actual)))
        270 465 660 30

    modifyIORef' datos $ \a ->

        a { controles =
                [ titulo
                , subtitulo
                , tituloCumplimiento
                , cumplimiento
                , resumen
                , totalHistorial
                ]
                ++ tarjetaTotal
                ++ tarjetaTomados
                ++ tarjetaPendientes
                ++ barras

          , panelActual = 101
          }

    redibujarInterfaz ventana

-- FORMULARIO DE MEDICAMENTOS

mostrarFormulario
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()
mostrarFormulario ventana instancia datos = do
    limpiarPanel datos
    let etiqueta texto x y ancho = crearEtiqueta ventana instancia texto x y ancho 25
        campo x y ancho = crearCampo ventana instancia x y ancho 35
        selector ident opciones x y ancho = crearSelector ventana instancia ident opciones x y ancho
    titulo <- crearTitulo ventana instancia "ADMINISTRAR MEDICAMENTOS" 270 15 700 35
    etiquetaNombre <- etiqueta "Nombre del medicamento:" 270 55 320
    (bordeNombre, nombreEdit) <- campo 270 80 320
    etiquetaDosis <- etiqueta "Dosis indicada:" 610 55 320
    (bordeDosis, dosisEdit) <- campo 610 80 320
    etiquetaFecha <- etiqueta "Fecha de inicio del tratamiento:" 270 125 660
    fechaEdit <- crearCalendarioEscalado ventana instancia 314 270 150 660 35
    aplicarEstiloFuente fechaEdit 314
    etiquetaHora <- etiqueta "Hora" 270 195 190
    etiquetaMinuto <- etiqueta "Minutos" 490 195 190
    etiquetaPeriodo <- etiqueta "AM / PM" 710 195 190
    horaEdit <- selector 311 D.horasDisponibles 270 220 200
    minutoEdit <- selector 312 D.minutosDisponibles 490 220 200
    periodoEdit <- selector 313 D.periodosDisponibles 710 220 220
    etiquetaFrecuencia <- etiqueta "Frecuencia (cada cuantas horas):" 270 260 320
    frecuenciaEdit <- selector 315 (map show ([1..48] :: [Int])) 270 285 320
    seleccionarIndice frecuenciaEdit 7
    etiquetaDuracion <- etiqueta "Duracion del tratamiento (dias):" 610 260 320
    (bordeDuracion, duracionEdit) <- campo 610 285 320
    ponerTexto duracionEdit "7"
    guardar <- crearBoton ventana instancia "Guardar tratamiento" 201 270 335 320 40
    limpiar <- crearBoton ventana instancia "Limpiar" 202 610 335 320 40
    tituloLista <- etiqueta "MEDICAMENTOS REGISTRADOS" 270 385 660
    (bordeLista, lista) <- crearControlEnmarcado ventana instancia "LISTBOX" "" 0x50210001 302 270 415 660 100
    editar <- crearBoton ventana instancia "Editar medicamento" 206 270 535 320 40
    eliminar <- crearBoton ventana instancia "Eliminar medicamento" 207 610 535 320 40
    let nuevoFormulario = Formulario
            { campoNombre = nombreEdit
            , campoDosis = dosisEdit
            , campoFecha = fechaEdit
            , campoHora = horaEdit
            , campoMinuto = minutoEdit
            , campoPeriodo = periodoEdit
            , campoFrecuencia = frecuenciaEdit
            , campoDuracion = duracionEdit
            , campoLista = lista
            , botonGuardar = guardar
            , botonCancelar = limpiar
            , tituloFormulario = titulo
            }
    modifyIORef' datos $ \a -> a
        { controles = [titulo, etiquetaNombre, bordeNombre, nombreEdit,
            etiquetaDosis, bordeDosis, dosisEdit, etiquetaFecha, fechaEdit,
            etiquetaHora, etiquetaMinuto, etiquetaPeriodo, horaEdit, minutoEdit,
            periodoEdit, etiquetaFrecuencia, frecuenciaEdit, etiquetaDuracion,
            bordeDuracion, duracionEdit, guardar, limpiar, tituloLista, bordeLista, lista,
            editar, eliminar]
        , formulario = Just nuevoFormulario
        , panelActual = 102
        , indiceEdicion = Nothing
        }
    actualizarLista datos
    redibujarInterfaz ventana

-- LISTA DE MEDICAMENTOS

agregarElementoLista :: HWND -> String -> IO ()

agregarElementoLista lista texto =

    withCWString texto $ \cadena -> do

        _ <- enviarMensajeWin32
            lista 0x0180 0
            (fromIntegral (ptrToIntPtr cadena))

        return ()

actualizarLista :: IORef Aplicacion -> IO ()
actualizarLista datos = do
    actual <- readIORef datos
    case formulario actual of
        Nothing -> return ()
        Just f -> do
            resultado <- E.try cargarTratamientos :: IO (Either E.IOException [T.Tratamiento])
            _ <- enviarMensajeWin32 (campoLista f) 0x0184 0 0
            case resultado of
                Left err -> agregarElementoLista (campoLista f) ("Error: " ++ show err)
                Right lista -> forM_ lista $ \t ->
                    agregarElementoLista (campoLista f) (mostrarResumenTratamiento t)

seleccionTratamiento :: HWND -> Formulario -> IO (Maybe T.Tratamiento)
seleccionTratamiento ventana f = do
    indice <- obtenerSeleccion f
    resultado <- E.try cargarTratamientos :: IO (Either E.IOException [T.Tratamiento])
    case resultado of
        Left err -> mostrarMensaje ventana (show err) >> return Nothing
        Right lista -> if indiceValido indice lista
            then return (Just (lista !! indice))
            else mostrarMensaje ventana "Selecciona un tratamiento." >> return Nothing

limpiarRecordatoriosTratamiento :: IORef Aplicacion -> Int -> IO ()
limpiarRecordatoriosTratamiento datos identificador =
    modifyIORef' datos $ \a -> a { recordatorios = filter
        (\r -> fst (A.claveRecordatorio r) /= identificador) (recordatorios a) }

mostrarRegistro :: Medicamento -> String

mostrarRegistro m =
    nombre m ++ " | " ++
    dosis m ++ " | " ++
    D.mostrarHorario12 (horario m) ++ " | " ++
    show (estado m) ++ "\r\n"

-- LIMPIAR FORMULARIO

limpiarCampos :: Formulario -> IO ()
limpiarCampos f = do
    ponerTexto (campoNombre f) ""
    ponerTexto (campoDosis f) ""
    C.reiniciarCalendario (campoFecha f)
    seleccionarIndice (campoHora f) 0
    seleccionarIndice (campoMinuto f) 0
    seleccionarIndice (campoPeriodo f) 0
    seleccionarIndice (campoFrecuencia f) 7
    ponerTexto (campoDuracion f) "7"

cancelarEdicion :: IORef Aplicacion -> IO ()

cancelarEdicion datos = do

    actual <- readIORef datos

    case formulario actual of

        Nothing -> return ()

        Just f -> do

            limpiarCampos f

            ponerTexto
                (botonGuardar f)
                "Guardar tratamiento"

            ponerTexto
                (botonCancelar f)
                "Limpiar"

            ponerTexto
                (tituloFormulario f)
                "ADMINISTRAR MEDICAMENTOS"

            _ <- enviarMensajeWin32
                (campoLista f)
                0x0186
                (fromIntegral (-1 :: Int))
                0

            modifyIORef' datos $ \a ->
                a { indiceEdicion = Nothing }

obtenerSeleccion :: Formulario -> IO Int

obtenerSeleccion f = do

    seleccion <- enviarMensajeWin32
        (campoLista f) 0x0188 0 0

    return (fromIntegral seleccion)

-- EDITAR MEDICAMENTOS

iniciarEdicion :: HWND -> IORef Aplicacion -> IO ()
iniciarEdicion ventana datos = do
    actual <- readIORef datos
    case formulario actual of
        Nothing -> return ()
        Just f -> do
            seleccionado <- seleccionTratamiento ventana f
            case seleccionado of
                Nothing -> return ()
                Just t -> do
                    _ <- C.establecerFecha (campoFecha f) (T.fechaInicio t)
                    ponerTexto (campoNombre f) (T.nombreTratamiento t)
                    ponerTexto (campoDosis f) (T.cantidadDosis t)
                    case D.convertirA12Horas (formatTime defaultTimeLocale "%H:%M" (T.horaInicio t)) of
                        Nothing -> return ()
                        Just (h,m,p) -> do
                            seleccionarValor (campoHora f) D.horasDisponibles h
                            seleccionarValor (campoMinuto f) D.minutosDisponibles m
                            seleccionarValor (campoPeriodo f) D.periodosDisponibles p
                    seleccionarIndice (campoFrecuencia f) (T.frecuenciaHoras t - 1)
                    ponerTexto (campoDuracion f) (show (T.duracionDias t))
                    ponerTexto (botonGuardar f) "Guardar cambios"
                    ponerTexto (botonCancelar f) "Cancelar edición"
                    ponerTexto (tituloFormulario f) ("EDITANDO: " ++ T.nombreTratamiento t)
                    modifyIORef' datos $ \a -> a { indiceEdicion = Just (T.idTratamiento t) }

-- GUARDAR MEDICAMENTO

leerTratamiento :: Formulario -> Int -> IO (Either String T.Tratamiento)
leerTratamiento f identificador = do
    n <- leerTexto (campoNombre f)
    d <- leerTexto (campoDosis f)
    fecha <- C.leerFecha (campoFecha f)
    h <- leerSelector (campoHora f)
    m <- leerSelector (campoMinuto f)
    p <- leerSelector (campoPeriodo f)
    frecuencia <- leerSelector (campoFrecuencia f)
    duracion <- leerTexto (campoDuracion f)
    let horaInicial = D.convertirA24Horas h m p >>= \texto ->
            (parseTimeM True defaultTimeLocale "%H:%M" texto :: Maybe TimeOfDay)
        horas = readMaybe frecuencia :: Maybe Int
        dias = readMaybe duracion :: Maybe Int
    case (fecha, horaInicial, horas, dias) of
        (Just fechaValida, Just horaValida, Just intervalo, Just cantidadDias) -> do
            let tratamiento = T.Tratamiento
                    { T.idTratamiento = identificador
                    , T.nombreTratamiento = n
                    , T.cantidadDosis = d
                    , T.fechaInicio = fechaValida
                    , T.horaInicio = horaValida
                    , T.frecuenciaHoras = intervalo
                    , T.duracionDias = cantidadDias
                    }
            if T.validarTratamiento tratamiento && cantidadDias <= 365 && intervalo <= 48
                then return (Right tratamiento)
                else return (Left "Revisa los datos: frecuencia de 1 a 48 horas y duracion de 1 a 365 dias.")
        _ -> return (Left "Completa correctamente todos los campos.")

guardarMedicamento :: HWND -> IORef Aplicacion -> IO ()
guardarMedicamento ventana datos = do
    actual <- readIORef datos
    case formulario actual of
        Nothing -> return ()
        Just f -> do
            resultado <- leerTratamiento f 1
            case resultado of
                Left mensaje -> mostrarMensaje ventana mensaje
                Right t -> do
                    guardado <- E.try (case indiceEdicion actual of
                        Nothing -> registrarTratamiento t
                        Just identificador -> actualizarTratamiento identificador t)
                        :: IO (Either E.IOException (Either String T.Tratamiento))
                    case guardado of
                        Left err -> mostrarMensaje ventana (show err)
                        Right (Left mensaje) -> mostrarMensaje ventana mensaje
                        Right (Right registrado) -> do
                            limpiarRecordatoriosTratamiento datos (T.idTratamiento registrado)
                            cancelarEdicion datos
                            actualizarLista datos
                            mostrarMensaje ventana ("Tratamiento guardado correctamente.\r\n" ++ mostrarResumenTratamiento registrado)

eliminarSeleccionado :: HWND -> IORef Aplicacion -> IO ()
eliminarSeleccionado ventana datos = do
    actual <- readIORef datos
    case formulario actual of
        Nothing -> return ()
        Just f -> do
            seleccionado <- seleccionTratamiento ventana f
            case seleccionado of
                Nothing -> return ()
                Just t -> do
                    confirmado <- confirmarEliminacion ventana
                        ("¿Deseas eliminar este tratamiento y sus dosis pendientes?\r\n" ++ mostrarResumenTratamiento t)
                    when confirmado $ do
                        resultado <- E.try (eliminarTratamiento (T.idTratamiento t))
                            :: IO (Either E.IOException (Either String ()))
                        case resultado of
                            Left err -> mostrarMensaje ventana (show err)
                            Right (Left mensaje) -> mostrarMensaje ventana mensaje
                            Right (Right ()) -> do
                                limpiarRecordatoriosTratamiento datos (T.idTratamiento t)
                                cancelarEdicion datos
                                actualizarLista datos
                                mostrarMensaje ventana "Tratamiento eliminado correctamente."

-- CONTROL DE HORARIOS

mostrarHorarios :: HWND -> HINSTANCE -> IORef Aplicacion -> IO ()
mostrarHorarios ventana instancia datos = do
    modifyIORef' datos $ \a -> a { filtroHorarios = Nothing }
    refrescarHorarios ventana instancia datos

refrescarHorarios :: HWND -> HINSTANCE -> IORef Aplicacion -> IO ()
refrescarHorarios ventana instancia datos = do
    limpiarPanel datos
    actual <- readIORef datos
    resultado <- E.try cargarTomas :: IO (Either E.IOException [T.TomaProgramada])
    let todas = either (const []) id resultado
        visibles = filter (\t -> maybe True (== localDay (T.fechaHoraProgramada t))
                            (filtroHorarios actual)) todas
    titulo <- crearTitulo ventana instancia "CONTROL DE HORARIOS" 270 20 660 35
    total <- crearEtiqueta ventana instancia ("Programadas: " ++ show (length visibles)) 270 65 210 30
    tomadas <- crearEtiqueta ventana instancia ("Tomadas: " ++ show (length (T.tomasConfirmadas visibles))) 490 65 210 30
    pendientes <- crearEtiqueta ventana instancia ("Pendientes: " ++ show (length (T.tomasPendientes visibles))) 710 65 220 30
    fecha <- crearCalendarioEscalado ventana instancia 316 270 110 210 35
    aplicarEstiloFuente fecha 316
    case filtroHorarios actual of
        Just dia -> do
            _ <- C.establecerFecha fecha dia
            return ()
        Nothing -> return ()
    filtrar <- crearBoton ventana instancia "Filtrar fecha" 209 490 110 210 35
    todasFechas <- crearBoton ventana instancia "Todas las fechas" 210 710 110 220 35
    etiqueta <- crearEtiqueta ventana instancia
        (maybe "Todas las fechas" (formatTime defaultTimeLocale "%d/%m/%Y") (filtroHorarios actual)) 270 155 660 25
    (bordeLista, lista) <- crearControlEnmarcado ventana instancia "LISTBOX" "" 0x50210001 301 270 185 660 280
    let filas = concat (zipWith filasDeGrupo [0 :: Int ..] (agruparPorMedicamento visibles))
    case resultado of
        Left err -> agregarElementoLista lista ("Error: " ++ show err)
        Right _ -> forM_ filas $ \(texto, _) -> agregarElementoLista lista texto
    boton <- crearBoton ventana instancia "Marcar como tomado" 203 270 485 320 40
    modifyIORef' datos $ \a -> a { controles = [titulo,total,tomadas,pendientes,fecha,filtrar,todasFechas,etiqueta,bordeLista,lista,boton], panelActual = 103, tomasVisibles = visibles, filasHorarios = map snd filas }
    redibujarInterfaz ventana

controlHorario :: IORef Aplicacion -> Int32 -> IO (Maybe HWND)
controlHorario datos identificador = do
    actual <- readIORef datos
    pares <- mapM (\c -> do i <- obtenerId c; return (c,i)) (controles actual)
    return $ case [c | (c,i) <- pares, i == identificador] of
        c:_ -> Just c
        [] -> Nothing

filtrarHorarios :: HWND -> HINSTANCE -> IORef Aplicacion -> IO ()
filtrarHorarios ventana instancia datos = do
    control <- controlHorario datos 316
    case control of
        Nothing -> return ()
        Just c -> do
            fecha <- C.leerFecha c
            case fecha of
                Nothing -> mostrarMensaje ventana "Selecciona una fecha valida."
                Just dia -> do
                    modifyIORef' datos $ \a -> a { filtroHorarios = Just dia }
                    refrescarHorarios ventana instancia datos

registrarToma :: HWND -> HINSTANCE -> IORef Aplicacion -> IO ()
registrarToma ventana instancia datos = do
    control <- controlHorario datos 301
    actual <- readIORef datos
    case control of
        Nothing -> return ()
        Just lista -> do
            seleccion <- enviarMensajeWin32 lista 0x0188 0 0
            let indice = fromIntegral seleccion :: Int
            case drop (max 0 indice) (filasHorarios actual) of
                Just t : _ | indice >= 0 -> do
                    ahora <- T.obtenerFechaHoraActual
                    if T.estadoToma t == T.DosisTomada
                        then mostrarMensaje ventana "Esta dosis ya esta confirmada."
                        else if T.fechaHoraProgramada t > ahora
                            then mostrarMensaje ventana "Esta dosis aun no alcanza su horario."
                            else do
                                resultado <- E.try (A.confirmarAlerta t) :: IO (Either E.IOException Bool)
                                case resultado of
                                    Left err -> mostrarMensaje ventana (show err)
                                    Right ok -> do
                                        modifyIORef' datos $ \a -> a { recordatorios = A.eliminarRecordatorio t (recordatorios a) }
                                        refrescarHorarios ventana instancia datos
                                        mostrarMensaje ventana (if ok then "Dosis confirmada correctamente." else "La dosis ya no esta pendiente.")
                _ -> mostrarMensaje ventana "Selecciona una dosis."

-- PANTALLA DE ALERTAS

mostrarAlertas
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()

mostrarAlertas ventana instancia datos = do

    limpiarPanel datos

    actual <- readIORef datos

    hora <- obtenerHoraActual
    resultadoTomas <- E.try cargarTomas :: IO (Either E.IOException [T.TomaProgramada])
    ahora <- T.obtenerFechaHoraActual
    let nuevasTomas = either (const []) id resultadoTomas
        vencidas = T.tomasVencidas ahora nuevasTomas
        futuras = T.proximasTomas ahora nuevasTomas
        textoTomas = concatMap (\t -> T.mostrarToma t ++ "\r\n")
        errorCarga = either (const "No se pudieron consultar los tratamientos.\r\n") (const "") resultadoTomas

    let pendientes =
            medicamentosVencidos hora (registros actual)

        proximos =
            proximosMedicamentos hora (registros actual)

    titulo <- crearTitulo ventana instancia
        "CENTRO DE ALERTAS"
        270 20 700 35

    reloj <- crearContador ventana instancia
        ("Hora actual: " ++ D.mostrarHorario12 hora)
        270 65 660 35

    aviso <- crearEtiqueta ventana instancia
        ("Horarios pendientes alcanzados: " ++
            show (length pendientes + length vencidas))
        270 110 660 25

    (bordePendientes, listaPendientes) <- crearControlEnmarcado ventana instancia
        "EDIT" "" 0x50200844
        703 270 145 660 140

    ponerTexto listaPendientes
        (errorCarga ++ if null pendientes && null vencidas
            then "No hay alertas pendientes."
            else textoTomas vencidas ++ concatMap mostrarRegistro pendientes)

    tituloProximos <- crearEtiqueta ventana instancia
        "PRÓXIMOS MEDICAMENTOS"
        270 305 660 25

    (bordeProximos, listaProximos) <- crearControlEnmarcado ventana instancia
        "EDIT" "" 0x50200844
        703 270 340 660 130

    ponerTexto listaProximos
        (errorCarga ++ if null proximos && null futuras
            then "No hay próximos medicamentos."
            else textoTomas futuras ++ concatMap mostrarRegistro proximos)

    actualizar <- crearBoton ventana instancia
        "Actualizar alertas"
        204 270 490 320 40

    informacion <- crearEtiqueta ventana instancia
        "Revisión automática cada 10 segundos."
        270 550 660 25

    modifyIORef' datos $ \a ->

        a { controles =
                [ titulo
                , reloj
                , aviso
                , bordePendientes
                , listaPendientes
                , tituloProximos
                , bordeProximos
                , listaProximos
                , actualizar
                , informacion
                ]

          , panelActual = 104
          }

    redibujarInterfaz ventana

-- ALERTAS AUTOMATICAS

revisarAlertas
    :: HWND -> HINSTANCE -> HBRUSH -> HBRUSH -> HBRUSH
    -> IORef Aplicacion -> IO ()
revisarAlertas ventana instancia fondo fondoBoton fondoCampo datos = do
    actual <- readIORef datos
    when (not (alertaAbierta actual)) $ do
        ahora <- T.obtenerFechaHoraActual
        let vigentes = A.limpiarRecordatorios ahora (recordatorios actual)
        modifyIORef' datos $ \a -> a { recordatorios = vigentes }
        resultado <- E.try (A.consultarAlertas vigentes)
            :: IO (Either E.IOException [T.TomaProgramada])
        case resultado of
            Left err -> do
                when (not (errorAlertas actual)) $ do
                    modifyIORef' datos $ \a -> a { errorAlertas = True, alertaAbierta = True }
                    mostrarMensaje ventana ("Error al consultar tratamientos: " ++ show err)
                        `E.finally` modifyIORef' datos (\a -> a { alertaAbierta = False })
            Right tomas -> do
                modifyIORef' datos $ \a -> a { errorAlertas = False }
                when (panelActual actual == 104) $
                    mostrarAlertas ventana instancia datos
                case tomas of
                    toma:_ -> do
                        modifyIORef' datos $ \a -> a { alertaAbierta = True }
                        resultadoVentana <- E.try (mostrarVentanaDosis ventana instancia fondo fondoBoton fondoCampo datos toma)
                            :: IO (Either E.IOException ())
                        case resultadoVentana of
                            Right () -> return ()
                            Left err -> do
                                ahoraError <- T.obtenerFechaHoraActual
                                modifyIORef' datos $ \a -> a
                                    { recordatorios = A.posponerAlerta ahoraError toma (recordatorios a) }
                                mostrarMensaje ventana ("No se pudo abrir la alerta: " ++ show err)
                                    `E.finally` modifyIORef' datos (\a -> a { alertaAbierta = False })
                    [] -> when (panelActual actual /= 0) $ do
                        let hora = formatTime defaultTimeLocale "%H:%M" ahora
                            nuevas = filter (`notElem` alertados actual)
                                (medicamentosVencidos hora (registros actual))
                        when (not (null nuevas)) $ do
                            modifyIORef' datos $ \a -> a
                                { alertados = alertados a ++ nuevas, alertaAbierta = True }
                            mostrarMensaje ventana
                                ("RECORDATORIO DE MEDICAMENTOS ANTERIORES\r\n\r\n"
                                ++ concatMap mostrarRegistro nuevas
                                ++ "\r\nConfirma la toma solo si ya la realizaste.")
                                `E.finally` modifyIORef' datos (\a -> a { alertaAbierta = False })

mostrarVentanaDosis
    :: HWND -> HINSTANCE -> HBRUSH -> HBRUSH -> HBRUSH
    -> IORef Aplicacion -> T.TomaProgramada -> IO ()
mostrarVentanaDosis padre instancia fondo fondoBoton fondoCampo datos toma = do
    actual <- readIORef datos
    disposicion <- readIORef disposicionActual
    let anchoAlerta = max 1 (round (540 * escalaActual disposicion)) :: Int32
        altoAlerta = max 1 (round (390 * escalaActual disposicion)) :: Int32
    ventana <- createWindow
        (mkClassName "MediControlAlerta")
        "MediControl - Recordatorio"
        0x00C80000
        Nothing Nothing (Just (fromIntegral anchoAlerta)) (Just (fromIntegral altoAlerta))
        (Just padre) Nothing instancia procedimiento
    let construir = do
            establecerIconos ventana (iconoPequeno actual) (iconoGrande actual)
            colorearBarraTitulo ventana
            _ <- crearCentrado ventana instancia "¡Es hora de tu medicamento!" 501 15 15 490 45
            _ <- crearControlEnmarcado ventana instancia "EDIT"
                (T.medicamentoToma toma ++ "\r\nDosis: " ++ T.cantidadToma toma
                ++ "\r\nFecha: " ++ A.fechaAlerta toma
                ++ "\r\nHora programada: " ++ A.horaAlerta toma)
                0x50200844 703 25 70 470 130
            _ <- crearCentrado ventana instancia "Confirma solo si ya realizaste la toma." 0 15 210 490 30
            _ <- crearBoton ventana instancia "Marcar como tomado" 201 25 250 470 40
            _ <- crearBoton ventana instancia "Recordarme en 5 minutos" 202 25 300 470 40
            _ <- showWindow ventana sW_SHOWNORMAL
            _ <- posicionarControl ventana (intPtrToPtr (-1)) 0 0 0 0 0x0013
            updateWindow ventana
    conDisposicion (disposicion { origenX = 0, origenY = 0 }) construir
        `E.onException` destroyWindow ventana
  where
    posponer ventana = do
        ahora <- T.obtenerFechaHoraActual
        modifyIORef' datos $ \a -> a
            { recordatorios = A.posponerAlerta ahora toma (recordatorios a) }
        destroyWindow ventana

    procedimiento ventana mensaje wParam lParam
        | mensaje == 0x0138 || mensaje == 0x0133 = do
            let contexto = intPtrToPtr (fromIntegral wParam)
                control = intPtrToPtr (fromIntegral lParam)
            ident <- obtenerId control
            let (color, brocha)
                    | ident == 201 || ident == 702 = (D.colorBoton, fondoBoton)
                    | ident == 202 || ident == 703 = (D.colorCampo, fondoCampo)
                    | otherwise = (D.colorFondo, fondo)
            _ <- cambiarColorTexto contexto D.colorTexto
            _ <- cambiarColorFondo contexto color
            return (fromIntegral (ptrToIntPtr brocha))
        | mensaje == wM_COMMAND = do
            case wParam .&. 0xFFFF of
                201 -> do
                    resultado <- E.try (A.confirmarAlerta toma)
                        :: IO (Either E.IOException Bool)
                    case resultado of
                        Left err -> mostrarMensaje ventana ("No se pudo guardar la toma: " ++ show err)
                        Right _ -> do
                            modifyIORef' datos $ \a -> a
                                { recordatorios = A.eliminarRecordatorio toma (recordatorios a) }
                            destroyWindow ventana
                202 -> posponer ventana
                _ -> return ()
            return 0
        | mensaje == 0x0010 = posponer ventana >> return 0
        | mensaje == wM_DESTROY = do
            modifyIORef' datos $ \a -> a { alertaAbierta = False }
            return 0
        | otherwise = defWindowProc (Just ventana) mensaje wParam lParam

-- HISTORIAL

mostrarRegistro12 :: RegistroHistorial -> String

mostrarRegistro12 registro =

    "Medicamento: " ++
    medicamentoHistorial registro ++ "\r\n" ++

    "Dosis: " ++
    dosisHistorial registro ++ "\r\n" ++

    "Horario programado: " ++
    D.mostrarHorario12
        (horarioProgramado registro) ++ "\r\n" ++

    "Fecha de registro: " ++
    fechaToma registro ++ "\r\n" ++

    "Hora de registro: " ++
    D.mostrarHorario12
        (take 5 (horaToma registro)) ++ "\r\n" ++

    "Estado: Tomado\r\n" ++
    "----------------------------------------\r\n\r\n"

mostrarHistorial
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()

mostrarHistorial ventana instancia datos = do

    limpiarPanel datos

    actual <- readIORef datos

    fechaActual <- obtenerFechaActual
    resultado <- E.try cargarArchivoTratamientos :: IO (Either E.IOException (DatosTratamientos, [RegistroDosis]))
    let registrosDosis = either (const []) (ordenarHistorialDosis . snd) resultado
        sinFecha = either (const []) (\(d, rs) -> filter (\t -> not (any (\r -> idTratamientoHistorial r == T.tratamientoToma t && idDosisHistorial r == T.idToma t) rs)) (T.tomasConfirmadas (tomasGuardadas d))) resultado
        hoyDosis = filter (\r -> formatTime defaultTimeLocale "%Y-%m-%d" (fechaHoraConfirmada r) == fechaActual) registrosDosis
        textoError = either (\e -> "Error al cargar historial: " ++ show e ++ "\r\n") (const "") resultado
        textoNuevo = concatMap mostrarRegistroDosis registrosDosis
        textoSinFecha = concatMap (\t -> T.mostrarToma t ++ "\r\nConfirmacion: fecha y hora no registradas\r\n\r\n") sinFecha

    let listaHistorial =
            ordenarHistorial (historial actual)

        registrosHoy =
            tomasPorFecha fechaActual listaHistorial

    titulo <- crearTitulo ventana instancia
        "HISTORIAL DE MEDICAMENTOS"
        270 20 700 35

    fecha <- crearEtiqueta ventana instancia
        ("Fecha actual: " ++ fechaActual)
        270 65 660 25

    total <- crearEtiqueta ventana instancia
        ("Total de tomas registradas: " ++
            show (totalTomas listaHistorial + length registrosDosis + length sinFecha))
        270 100 660 25

    tomasHoy <- crearEtiqueta ventana instancia
        ("Tomas registradas hoy: " ++
            show (length registrosHoy + length hoyDosis))
        270 135 660 25

    tituloLista <- crearEtiqueta ventana instancia
        "REGISTRO DE TOMAS"
        270 180 660 25

    (bordeHistorial, lista) <- crearControlEnmarcado ventana instancia
        "EDIT" "" 0x50200844
        703 270 210 660 300

    ponerTexto lista
        (if null listaHistorial && null registrosDosis && null sinFecha && null textoError
            then "Todavía no hay tomas registradas."
            else textoError ++ textoNuevo ++ textoSinFecha ++ concatMap mostrarRegistro12 listaHistorial)

    actualizar <- crearBoton ventana instancia
        "Actualizar historial"
        205 270 530 320 40

    modifyIORef' datos $ \a ->

        a { controles =
                [ titulo
                , fecha
                , total
                , tomasHoy
                , tituloLista
                , bordeHistorial
                , lista
                , actualizar
                ]

          , panelActual = 105
          }

    redibujarInterfaz ventana

-- ESTADISTICAS

mostrarEstadisticas
    :: HWND -> HINSTANCE
    -> IORef Aplicacion -> IO ()
mostrarEstadisticas ventana instancia datos = do
    resultado <- E.try cargarArchivoTratamientos
        :: IO (Either E.IOException (DatosTratamientos, [RegistroDosis]))
    case resultado of
        Left err -> mostrarMensaje ventana ("Error al cargar estadisticas: " ++ show err)
        Right (guardados, historialDosis) -> do
            limpiarPanel datos
            ahora <- T.obtenerFechaHoraActual
            let resumen = Est.generarEstadisticasTratamientos
                    (tratamientosGuardados guardados)
                    (tomasGuardadas guardados) historialDosis ahora
                total = Est.dosisProgramadas resumen
                tomadas = Est.dosisTomadas resumen
                pendientes = Est.dosisPendientes resumen
                vencidas = Est.dosisVencidas resumen
                etiqueta texto x y ancho = crearEtiqueta ventana instancia texto x y ancho 25
                barra ident x cantidad = do
                    let alto = Est.calcularAlturaBarra cantidad total 100
                    c <- crearControl ventana instancia "STATIC" "" 0x50000000
                        ident x (350 - fromIntegral alto) 100 (fromIntegral (max 1 alto))
                    when (alto == 0) $ do
                        _ <- showWindow c sW_HIDE
                        return ()
                    return c
            titulo <- crearTitulo ventana instancia "ESTADÍSTICAS DE CUMPLIMIENTO" 270 20 700 35
            fecha <- etiqueta ("Tratamientos: " ++ show (Est.totalTratamientos resumen) ++ " | Dosis programadas: " ++ show total) 270 65 660
            tarjetaTomadas <- crearTarjeta ventana instancia "TOMADAS" tomadas 412 270 100
            tarjetaPendientes <- crearTarjeta ventana instancia "FUTURAS" pendientes 413 500 100
            tarjetaVencidas <- crearTarjeta ventana instancia "VENCIDAS" vencidas 411 730 100
            grafica <- etiqueta "DISTRIBUCIÓN DE DOSIS" 270 215 660
            b1 <- barra 402 320 tomadas
            b2 <- barra 403 550 pendientes
            b3 <- barra 401 780 vencidas
            t1 <- etiqueta ("Tomadas: " ++ show tomadas) 290 365 200
            t2 <- etiqueta ("Futuras: " ++ show pendientes) 520 365 200
            t3 <- etiqueta ("Vencidas: " ++ show vencidas) 750 365 200
            cumplimiento <- crearContador ventana instancia
                ("Cumplimiento: " ++ Est.mostrarCumplimientoDosis resumen) 270 405 660 35
            barras <- crearBarraProgreso ventana instancia (Est.cumplimientoDosis resumen) 270 450 660 25
            puntualidad <- etiqueta ("Puntualidad (5 min): " ++ Est.mostrarPuntualidadDosis resumen) 270 490 660
            hoy <- etiqueta ("Confirmaciones hoy: " ++ show (Est.confirmacionesHoy resumen) ++ " | Con hora registrada: " ++ show (Est.confirmacionesRegistradas resumen)) 270 525 660
            actualizar <- crearBoton ventana instancia "Actualizar estadísticas" 208 270 570 320 40
            modifyIORef' datos $ \a -> a
                { controles = [titulo, fecha, grafica, b1, b2, b3, t1, t2, t3, cumplimiento, puntualidad, hoy, actualizar]
                    ++ tarjetaTomadas ++ tarjetaPendientes ++ tarjetaVencidas ++ barras
                , panelActual = 107 }
            redibujarInterfaz ventana

-- EVENTOS Y COLORES

procedimientoVentana
    :: HINSTANCE
    -> HBRUSH
    -> HBRUSH
    -> HBRUSH
    -> HBRUSH
    -> HBRUSH
    -> HBRUSH
    -> HBRUSH
    -> IORef Aplicacion
    -> WindowClosure

procedimientoVentana
    instancia
    fondo
    fondoBoton
    fondoLila
    fondoVerde
    fondoSeleccionado
    fondoPendiente
    fondoCampo
    datos
    ventana mensaje wParam lParam

    | mensaje == 0x0138 ||
      mensaje == 0x0133 = do

        let contexto =
                intPtrToPtr (fromIntegral wParam)

            control =
                intPtrToPtr (fromIntegral lParam)

        identificador <- obtenerId control

        actual <- readIORef datos

        let esMenu =
                identificador >= 101 &&
                identificador <= 107

            esBoton =
                identificador == 100 ||
                identificador == 108 ||
                esMenu ||
                (identificador >= 201 &&
                 identificador <= 210)

            seleccionado =
                esMenu &&
                fromIntegral identificador ==
                    panelActual actual

            (colorFondo, brocha)

                | identificador == 100 ||
                  identificador == 108 =
                    (D.colorSeleccionado,
                     fondoSeleccionado)

                | seleccionado =
                    (D.colorSeleccionado,
                     fondoSeleccionado)

                | identificador `elem`
                    [401,411,421,431] =
                    (lilaPastel, fondoLila)

                | identificador `elem`
                    [402,412,422,432] =
                    (verdePastel, fondoVerde)

                | identificador `elem`
                    [403,413,423,433] =
                    (D.colorPendiente, fondoPendiente)

                | identificador == 701 ||
                  identificador == 703 =
                    (D.colorCampo, fondoCampo)

                | identificador == 702 =
                    (D.colorBorde, fondoSeleccionado)

                | identificador == 404 =
                    (rosaBoton, fondoBoton)

                | identificador == 405 =
                    (verdePastel, fondoVerde)

                | esBoton =
                    (rosaBoton, fondoBoton)

                | otherwise =
                    (rosaClaro, fondo)

        _ <- cambiarColorTexto
            contexto rosaOscuro

        _ <- cambiarColorFondo
            contexto colorFondo

        return
            (fromIntegral (ptrToIntPtr brocha))

    -- CAMBIO DE TAMANO (maximizar, pantalla completa, arrastrar)

    | mensaje == 0x0005 = do

        when (fromIntegral wParam /= (1 :: Int)) $ do

            let ancho = fromIntegral (lParam .&. 0xFFFF)
                alto = fromIntegral
                    ((lParam `shiftR` 16) .&. 0xFFFF)

            when (ancho > 0 && alto > 0) $
                reajustarInterfaz ventana datos ancho alto

        return 0

    -- TAMANO MINIMO DE LA VENTANA

    | mensaje == 0x0024 && lParam /= 0 = do

        factor <- obtenerEscalaDpi

        let info = intPtrToPtr (fromIntegral lParam)
                :: Ptr Int32

        pokeElemOff info 6 (round (780 * factor))
        pokeElemOff info 7 (round (560 * factor))

        return 0

    -- TEMPORIZADOR

    | mensaje == 0x0113 && wParam == 1 = do

        revisarAlertas ventana instancia fondo fondoBoton fondoCampo datos

        return 0

    -- ACCIONES DE LOS BOTONES

    | mensaje == wM_COMMAND = do

        case wParam .&. 0xFFFF of

            100 ->
                ingresarSistema ventana instancia datos

            108 ->
                alternarMenu ventana datos

            101 -> do

                cerrarMenu ventana datos

                mostrarInicio ventana instancia datos

            102 -> do

                cerrarMenu ventana datos

                mostrarFormulario ventana instancia datos

            103 -> do

                cerrarMenu ventana datos

                mostrarHorarios ventana instancia datos

            104 -> do

                cerrarMenu ventana datos

                mostrarAlertas ventana instancia datos

            105 -> do

                cerrarMenu ventana datos

                mostrarHistorial ventana instancia datos

            106 ->
                destroyWindow ventana

            107 -> do

                cerrarMenu ventana datos

                mostrarEstadisticas ventana instancia datos

            201 ->
                guardarMedicamento ventana datos

            202 ->
                cancelarEdicion datos

            203 ->
                registrarToma ventana instancia datos

            204 ->
                revisarAlertas ventana instancia fondo fondoBoton fondoCampo datos

            205 ->
                mostrarHistorial ventana instancia datos

            206 ->
                iniciarEdicion ventana datos

            207 ->
                eliminarSeleccionado ventana datos

            208 ->
                mostrarEstadisticas ventana instancia datos

            209 -> filtrarHorarios ventana instancia datos

            210 -> mostrarHorarios ventana instancia datos

            _ -> return ()

        return 0

    -- CERRAR APLICACION

    | mensaje == wM_DESTROY = do

        _ <- detenerTemporizador ventana 1

        postQuitMessage 0

        return 0

    | otherwise =

        defWindowProc
            (Just ventana)
            mensaje
            wParam
            lParam
