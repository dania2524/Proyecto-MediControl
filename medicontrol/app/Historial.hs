module Historial where
import qualified Tratamientos as T
import Medicamentos
import Data.Time
import Data.List (sortOn)
import Data.Ord (Down(..))

-- ESTRUCTURA DEL HISTORIAL

data RegistroHistorial = RegistroHistorial
    { medicamentoHistorial :: String
    , dosisHistorial :: String
    , horarioProgramado :: String
    , fechaToma :: String
    , horaToma :: String
    } deriving (Show, Read, Eq)


-- CREAR REGISTRO DE UNA TOMA

crearRegistroHistorial
    :: Medicamento -> IO RegistroHistorial

crearRegistroHistorial medicamento = do

    tiempo <- getZonedTime

    let fecha =
            formatTime
                defaultTimeLocale "%Y-%m-%d" tiempo

        hora =
            formatTime
                defaultTimeLocale "%H:%M:%S" tiempo

    return RegistroHistorial
        { medicamentoHistorial = nombre medicamento
        , dosisHistorial = dosis medicamento
        , horarioProgramado = horario medicamento
        , fechaToma = fecha
        , horaToma = hora
        }


-- AGREGAR REGISTRO AL HISTORIAL

agregarHistorial
    :: RegistroHistorial
    -> [RegistroHistorial]
    -> [RegistroHistorial]

agregarHistorial registro lista =
    registro : lista


-- ORDENAR HISTORIAL

ordenarHistorial
    :: [RegistroHistorial]
    -> [RegistroHistorial]

ordenarHistorial =
    sortOn
        (\r -> Down (fechaToma r, horaToma r))


-- TOTAL DE TOMAS REGISTRADAS

totalTomas :: [RegistroHistorial] -> Int

totalTomas = length


-- CONSULTAR TOMAS POR FECHA

tomasPorFecha
    :: String
    -> [RegistroHistorial]
    -> [RegistroHistorial]

tomasPorFecha fecha =
    filter (\r -> fechaToma r == fecha)


-- OBTENER FECHA ACTUAL

obtenerFechaActual :: IO String

obtenerFechaActual = do

    tiempo <- getZonedTime

    return
        (formatTime
            defaultTimeLocale "%Y-%m-%d" tiempo)


-- MOSTRAR REGISTRO DEL HISTORIAL

mostrarRegistroHistorial
    :: RegistroHistorial -> String

mostrarRegistroHistorial registro =

    "Medicamento: "
    ++ medicamentoHistorial registro
    ++ "\r\n"

    ++ "Dosis: "
    ++ dosisHistorial registro
    ++ "\r\n"

    ++ "Horario programado: "
    ++ horarioProgramado registro
    ++ "\r\n"

    ++ "Fecha de registro: "
    ++ fechaToma registro
    ++ "\r\n"

    ++ "Hora de registro: "
    ++ horaToma registro
    ++ "\r\n"

    ++ "Estado: Tomado"
    ++ "\r\n"

    ++ "----------------------------------------"
    ++ "\r\n\r\n"


-- =========================================
-- HISTORIAL DE DOSIS PROGRAMADAS
-- =========================================

data RegistroDosis = RegistroDosis
    { idTratamientoHistorial :: Int
    , idDosisHistorial :: Int
    , nombreDosisHistorial :: String
    , cantidadDosisHistorial :: String
    , fechaHoraPrevista :: LocalTime
    , fechaHoraConfirmada :: LocalTime
    } deriving (Show, Read, Eq)


-- CREAR REGISTRO DE DOSIS

crearRegistroDosis
    :: T.TomaProgramada
    -> IO RegistroDosis

crearRegistroDosis toma = do

    ahora <- T.obtenerFechaHoraActual

    return RegistroDosis

        { idTratamientoHistorial =
            T.tratamientoToma toma

        , idDosisHistorial =
            T.idToma toma

        , nombreDosisHistorial =
            T.medicamentoToma toma

        , cantidadDosisHistorial =
            T.cantidadToma toma

        , fechaHoraPrevista =
            T.fechaHoraProgramada toma

        , fechaHoraConfirmada =
            ahora
        }


-- ORDENAR HISTORIAL DE DOSIS

ordenarHistorialDosis
    :: [RegistroDosis]
    -> [RegistroDosis]

ordenarHistorialDosis =

    sortOn
        (\r -> Down (fechaHoraConfirmada r))


-- CONSULTAR HISTORIAL POR FECHA

historialDosisPorFecha
    :: Day
    -> [RegistroDosis]
    -> [RegistroDosis]

historialDosisPorFecha fecha =

    filter
        (\r ->
            localDay (fechaHoraConfirmada r)
                == fecha)


-- DIFERENCIA EN SEGUNDOS

diferenciaSegundos
    :: RegistroDosis
    -> NominalDiffTime

diferenciaSegundos registro =

    diffLocalTime

        (fechaHoraConfirmada registro)

        (fechaHoraPrevista registro)


-- DIFERENCIA EN MINUTOS

diferenciaMinutos
    :: RegistroDosis
    -> Int

diferenciaMinutos registro =

    truncate
        (diferenciaSegundos registro / 60)


-- CONFIRMACION DENTRO DE CINCO MINUTOS

confirmadaATiempo
    :: RegistroDosis
    -> Bool

confirmadaATiempo registro =

    diferenciaSegundos registro >= 0

    && diferenciaSegundos registro <= 300


-- TOTAL DE DOSIS CONFIRMADAS

totalDosisHistorial
    :: [RegistroDosis]
    -> Int

totalDosisHistorial = length


-- TOTAL DE CONFIRMACIONES A TIEMPO

totalDosisATiempo
    :: [RegistroDosis]
    -> Int

totalDosisATiempo =

    length . filter confirmadaATiempo


-- PORCENTAJE DE PUNTUALIDAD

porcentajePuntualidad
    :: [RegistroDosis]
    -> Double

porcentajePuntualidad [] = 0

porcentajePuntualidad registros =

    fromIntegral
        (totalDosisATiempo registros)

    / fromIntegral (length registros)

    * 100


-- MOSTRAR DIFERENCIA DE TIEMPO

mostrarDiferencia
    :: RegistroDosis
    -> String

mostrarDiferencia registro

    | diferenciaSegundos registro < 0 =

        "Confirmacion anticipada"

    | confirmadaATiempo registro =

        "Confirmada dentro de 5 minutos"

    | otherwise =

        show (diferenciaMinutos registro)

        ++ " minutos de diferencia"


-- MOSTRAR REGISTRO COMPLETO

mostrarRegistroDosis
    :: RegistroDosis
    -> String

mostrarRegistroDosis registro =

    "Medicamento: "

    ++ nombreDosisHistorial registro

    ++ "\r\nDosis: "

    ++ cantidadDosisHistorial registro

    ++ "\r\nFecha y hora programadas: "

    ++ T.mostrarFechaHora
        (fechaHoraPrevista registro)

    ++ "\r\nHora de confirmacion: "

    ++ formatTime defaultTimeLocale "%I:%M %p"
        (fechaHoraConfirmada registro)

    ++ "\r\nEstado: Tomado"

    ++ "\r\nConfirmacion: "

    ++ mostrarDiferencia registro

    ++ "\r\n"

    ++ "----------------------------------------"

    ++ "\r\n\r\n"

