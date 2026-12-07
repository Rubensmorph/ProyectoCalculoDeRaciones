module Motor
  ( Solicitud (..)
  , ErrorEntrada (..)
  , ejecutar
  , ejecutarReporte
  , validarEntrada
  ) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)

import Escenarios (simularLotes)
import Optimizador (ConfigOptimizador)
import ReporteDatos (ReporteLote, construirReporte)
import Tipos

-- | Solicitud sin estado: todo lo necesario para ejecutar.
data Solicitud = Solicitud
  { solEntrada :: Entrada
  , solConfig  :: ConfigOptimizador
  } deriving (Eq, Show)

-- | Errores de coherencia de la entrada, independientes del CSV.
data ErrorEntrada
  = EntradaSinCatalogo
  | EntradaSinLotes
  | LotesDuplicados [Text]
  | EscenariosDuplicados [Text]
  deriving (Eq, Show)

-- | Punto unico de calculo para CLI y GUI.
ejecutar :: Solicitud -> [Comparativa]
ejecutar sol = simularLotes (solConfig sol) (solEntrada sol)

-- | Ejecucion con reporte estructurado listo para serializar.
ejecutarReporte :: Solicitud -> [ReporteLote]
ejecutarReporte = map construirReporte . ejecutar

-- | Validacion de coherencia de una 'Entrada' ya construida.
validarEntrada :: Entrada -> [ErrorEntrada]
validarEntrada ent =
  concat
    [ [EntradaSinCatalogo | Map.null (entCatalogo ent)]
    , [EntradaSinLotes | null (entLotes ent)]
    , [LotesDuplicados dupsLotes | not (null dupsLotes)]
    , [EscenariosDuplicados dupsEscenarios | not (null dupsEscenarios)]
    ]
  where
    dupsLotes = repetidosDe
      [t | IdLote t <- map loteId (entLotes ent)]
    dupsEscenarios = repetidosDe
      [t | IdEscenario t <- map escId (entEscenarios ent)]

repetidosDe :: Ord a => [a] -> [a]
repetidosDe xs =
  [ x | (x, n) <- Map.toList (Map.fromListWith (+) [(x, 1 :: Int) | x <- xs])
      , n > 1
  ]
