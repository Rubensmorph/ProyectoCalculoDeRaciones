module ReporteDatos
  ( EstadoFila (..)
  , FilaEscenario (..)
  , ReporteLote (..)
  , construirReporte
  ) where

import Data.List.NonEmpty (toList)
import qualified Data.Map.Strict as Map

import Tipos

-- | Estado de una fila del reporte.
data EstadoFila = FilaValida | FilaInfactible
  deriving (Eq, Show)

-- | Datos de un escenario listos para tablas y graficas (sin texto de
--   presentacion).
data FilaEscenario = FilaEscenario
  { feEscenario    :: IdEscenario
  , feEstado       :: EstadoFila
  , feCostoKg      :: Maybe Double
  , feCostoLoteDia :: Maybe Double
  , feDeltaVsBase  :: Maybe Double
  , feMezcla       :: [(IdInsumo, Double)]
  , feMotivos      :: [MotivoInvalidez]
  } deriving (Eq, Show)

data ReporteLote = ReporteLote
  { rlLote  :: IdLote
  , rlFilas :: [FilaEscenario]
  } deriving (Eq, Show)

-- | Convierte una comparativa en datos estructurados para la GUI.
construirReporte :: Comparativa -> ReporteLote
construirReporte cmp =
  ReporteLote
    { rlLote  = loteId (cmpLote cmp)
    , rlFilas = filaBase : map (filaEscenario base) (cmpEscenarios cmp)
    }
  where
    base = cmpBase cmp
    filaBase = filaDe base (Just 0.0)
    filaEscenario b re = filaDe re (deltaLocal re b)

filaDe :: ResultadoEscenario -> Maybe Double -> FilaEscenario
filaDe re mdelta =
  case reResultado re of
    Right r ->
      FilaEscenario
        { feEscenario    = escId (reEscenario re)
        , feEstado       = FilaValida
        , feCostoKg      = Just (resCostoKg r)
        , feCostoLoteDia = Just (resCostoLoteDia r)
        , feDeltaVsBase  = mdelta
        , feMezcla       = mezclaLista (resMezcla r)
        , feMotivos      = []
        }
    Left err ->
      FilaEscenario
        { feEscenario    = escId (reEscenario re)
        , feEstado       = FilaInfactible
        , feCostoKg      = Nothing
        , feCostoLoteDia = Nothing
        , feDeltaVsBase  = Nothing
        , feMezcla       = []
        , feMotivos      = motivosDeError err
        }

mezclaLista :: Mezcla -> [(IdInsumo, Double)]
mezclaLista (Mezcla fr) =
  [(iid, f) | (iid, Fraccion f) <- Map.toAscList fr]

motivosDeError :: ErrorOptimizacion -> [MotivoInvalidez]
motivosDeError err = case err of
  Infactible ms -> toList ms
  _             -> []

deltaLocal :: ResultadoEscenario -> ResultadoEscenario -> Maybe Double
deltaLocal a b =
  case (reResultado a, reResultado b) of
    (Right x, Right y) -> Just (resCostoLoteDia x - resCostoLoteDia y)
    _                  -> Nothing
