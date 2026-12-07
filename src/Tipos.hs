module Tipos
  ( IdInsumo(..)
  , IdLote(..)
  , IdEscenario(..)
  , CostoKg(..)
  , Fraccion(..)
  , mkFraccion
  , Catalogo
  , Nutriente(..)
  , Especie(..)
  , Etapa(..)
  , Insumo(..)
  , RangoNutricional(..)
  , RequerimientoLote(..)
  , Mezcla(..)
  , MotivoInvalidez(..)
  , Veredicto(..)
  , ResultadoEvaluacion(..)
  , Objetivo(..)
  , Ajuste(..)
  , Escenario(..)
  , ErrorOptimizacion(..)
  , ResultadoEscenario(..)
  , Comparativa(..)
  , Entrada(..)
  , FuenteCsv(..)
  , ErrorParseo(..)
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)

-- | Identificadores y unidades tipadas para evitar mezclar valores incompatibles.
newtype IdInsumo    = IdInsumo Text    deriving (Eq, Ord, Show)
newtype IdLote      = IdLote Text      deriving (Eq, Ord, Show)
newtype IdEscenario = IdEscenario Text deriving (Eq, Ord, Show)
newtype CostoKg     = CostoKg Double   deriving (Eq, Ord, Show)  -- MXN/kg
newtype Fraccion    = Fraccion Double  deriving (Eq, Ord, Show)  -- en [0,1]

-- | Constructor inteligente puro para fracciones en [0, 1].
mkFraccion :: Double -> Maybe Fraccion
mkFraccion x
  | isNaN x || isInfinite x = Nothing
  | x >= 0.0 && x <= 1.0    = Just (Fraccion x)
  | otherwise               = Nothing

type Catalogo = Map IdInsumo Insumo

data Nutriente = Proteina | Energia | Fibra | Calcio | Fosforo
  deriving (Eq, Ord, Show, Enum, Bounded)

data Especie = Bovino | Porcino | Avicola | Ovino | Caprino
  deriving (Eq, Ord, Show, Enum, Bounded)

data Etapa = Inicio | Crecimiento | Engorda | Lactancia | Mantenimiento
  deriving (Eq, Ord, Show, Enum, Bounded)

data Insumo = Insumo
  { insumoId      :: IdInsumo
  , insumoNombre  :: Text
  , insumoCostoKg :: CostoKg
  , insumoAporte  :: Map Nutriente Double  -- aporte por kg de insumo
  , insumoInclMin :: Fraccion
  , insumoInclMax :: Fraccion
  } deriving (Eq, Show)

data RangoNutricional = RangoNutricional
  { rangoMin :: Double
  , rangoMax :: Maybe Double               -- Nothing = sin limite superior
  } deriving (Eq, Show)

data RequerimientoLote = RequerimientoLote
  { loteId             :: IdLote
  , loteEspecie        :: Especie
  , loteEtapa          :: Etapa
  , loteCabezas        :: Int
  , loteConsumoKgCab   :: Double             -- kg de racion por cabeza por dia
  , loteDias           :: Int
  , lotePresupuestoDia :: Double             -- MXN/dia para todo el lote
  , loteRangos         :: Map Nutriente RangoNutricional
  } deriving (Eq, Show)

-- | Una mezcla son proporciones por kg de racion (suma esperada = 1).
newtype Mezcla = Mezcla { fracciones :: Map IdInsumo Fraccion }
  deriving (Eq, Show)

data MotivoInvalidez
  = DeficitNutricional Nutriente Double Double   -- minimo requerido, aportado
  | ExcesoNutricional Nutriente Double Double    -- maximo permitido, aportado
  | InclusionSobreMaximo IdInsumo Double Double  -- maximo permitido, usado
  | InclusionBajoMinimo IdInsumo Double Double   -- minimo exigido, usado
  | SumaFraccionesInvalida Double                -- suma observada
  | InsumoDesconocido IdInsumo
  | SobreCostoPresupuesto Double Double          -- presupuesto/dia, costo/dia
  | CapacidadInsuficiente Double                 -- suma de inclusiones maximas
  | MinimosIncompatibles Double                  -- suma de inclusiones minimas
  deriving (Eq, Show)

data Veredicto
  = Valida
  | Invalida (NonEmpty MotivoInvalidez)
  deriving (Eq, Show)

data ResultadoEvaluacion = ResultadoEvaluacion
  { resMezcla       :: Mezcla
  , resAporte       :: Map Nutriente Double
  , resCostoKg      :: Double
  , resCostoLoteDia :: Double
  , resVeredicto    :: Veredicto
  } deriving (Eq, Show)

data Objetivo = Todos | Solo Text
  deriving (Eq, Show)

data Ajuste
  = FactorCosto Objetivo Double          -- multiplica costo de insumo(s)
  | ExcluirInsumo IdInsumo               -- retira del catalogo
  | TopeInclusion IdInsumo Fraccion      -- reduce inclusion maxima
  | FactorPresupuesto Objetivo Double    -- escala el presupuesto de lote(s)
  | FactorRequerimiento Nutriente Double -- escala el minimo exigido
  deriving (Eq, Show)

data Escenario = Escenario
  { escId          :: IdEscenario
  , escDescripcion :: Text
  , escAjustes     :: [Ajuste]
  } deriving (Eq, Show)

data ErrorOptimizacion
  = SinInsumosDisponibles
  | Infactible (NonEmpty MotivoInvalidez)
  | LimiteNodosExcedido Int
  | ConfiguracionInvalida Int   -- cfgPasoPct no divide 100 (seccion 3.3)
  deriving (Eq, Show)

data ResultadoEscenario = ResultadoEscenario
  { reEscenario :: Escenario
  , reResultado :: Either ErrorOptimizacion ResultadoEvaluacion
  } deriving (Eq, Show)

data Comparativa = Comparativa
  { cmpLote       :: RequerimientoLote
  , cmpBase       :: ResultadoEscenario
  , cmpEscenarios :: [ResultadoEscenario]
  } deriving (Eq, Show)

data Entrada = Entrada
  { entCatalogo   :: Catalogo
  , entLotes      :: [RequerimientoLote]
  , entEscenarios :: [Escenario]
  } deriving (Eq, Show)

data FuenteCsv = FuenteInsumos | FuenteLotes | FuenteEscenarios
  deriving (Eq, Show)

data ErrorParseo
  = ArchivoNoLegible FuenteCsv Text
  | ArchivoSinDatos FuenteCsv
  | EncabezadoInvalido FuenteCsv [Text] [Text]       -- esperado, hallado
  | NumeroColumnasInvalido FuenteCsv Int Int Int     -- linea, esperadas, halladas
  | CampoNoNumerico FuenteCsv Int Text Text          -- linea, columna, valor
  | ValorFueraDeRango FuenteCsv Int Text Double      -- linea, columna, valor
  | EnumeracionDesconocida FuenteCsv Int Text Text   -- linea, columna, valor
  | RangoInvertido FuenteCsv Int Nutriente
  | IdDuplicado FuenteCsv Int Text
  | ReferenciaInexistente FuenteCsv Int Text
  deriving (Eq, Show)
