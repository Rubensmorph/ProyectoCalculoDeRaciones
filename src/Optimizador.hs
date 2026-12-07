module Optimizador
  ( ConfigOptimizador (..)
  , optimizar
  , diagnosticarInfactibilidad
  ) where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), toList)
import qualified Data.Map.Strict as Map

import Tipos
import Validacion (epsilon, validarMezcla)

-- | Configuracion de la busqueda.
--   cfgPasoPct debe dividir 100 (p. ej. 1, 2, 4, 5, 10, 20, 25, 50, 100).
data ConfigOptimizador = ConfigOptimizador
  { cfgPasoPct  :: Int
  , cfgMaxNodos :: Maybe Int
  } deriving (Eq, Show)

-- ============================================================================
-- Estado interno de la busqueda
-- ============================================================================

data Entorno = Entorno
  { optPaso     :: Int
  , optTamPaso  :: Double          -- fraccion de un paso (cfgPasoPct / 100)
  , optMaxNodos :: Maybe Int
  , optCatalogo :: Catalogo
  , optLote     :: RequerimientoLote
  }

data Acumulado = Acumulado
  { acPasos  :: Map.Map IdInsumo Int
  , acCosto  :: Double
  , acAporte :: Map.Map Nutriente Double
  }

data Mejor = Mejor
  { mejorCand  :: Maybe (Map.Map IdInsumo Int, Double)
  , mejorNodos :: Int
  }

epsCosto :: Double
epsCosto = 1e-9

-- ============================================================================
-- API publica
-- ============================================================================

-- | Busca la mezcla valida de minimo costo en una malla de pasos enteros.
optimizar :: ConfigOptimizador -> Catalogo -> RequerimientoLote
          -> Either ErrorOptimizacion ResultadoEvaluacion
optimizar cfg cat lote
  | paso <= 0 || 100 `mod` paso /= 0 =
      Left (ConfiguracionInvalida (cfgPasoPct cfg))
  | Map.null cat =
      Left SinInsumosDisponibles
  | otherwise =
      let total   = 100 `div` paso
          insumos = ordenarInsumos cat
          env     = Entorno paso (fromIntegral paso / 100.0) (cfgMaxNodos cfg) cat lote
          acc0    = Acumulado
            { acPasos  = Map.empty
            , acCosto  = 0.0
            , acAporte = Map.fromList [(n, 0.0) | n <- todosNutrientes]
            }
          mejor0  = Mejor { mejorCand = Nothing, mejorNodos = 0 }
      in case buscar env insumos total acc0 mejor0 of
           Left err -> Left err
           Right mejor ->
             case mejorCand mejor of
               Nothing -> Left (Infactible (diagnosticarInfactibilidad cat lote))
               Just (pasos, _) ->
                 Right (validarMezcla cat lote (construirMezcla env pasos))
  where
    paso = cfgPasoPct cfg

-- | Explicacion estructurada de por que no existe mezcla factible.
diagnosticarInfactibilidad :: Catalogo -> RequerimientoLote -> NonEmpty MotivoInvalidez
diagnosticarInfactibilidad cat lote =
  let insumos = Map.elems cat
      sumMax  = sum [f | i <- insumos, Fraccion f <- [insumoInclMax i]]
      sumMin  = sum [f | i <- insumos, Fraccion f <- [insumoInclMin i]]
  in if sumMax < 1.0 - epsilon
       then CapacidadInsuficiente sumMax :| []
       else if sumMin > 1.0 + epsilon
         then MinimosIncompatibles sumMin :| []
         else case motivosDiagnostico cat lote of
                []      -> MinimosIncompatibles sumMin :| []
                (m : ms) -> m :| ms

-- ============================================================================
-- Busqueda recursiva con poda
-- ============================================================================

todosNutrientes :: [Nutriente]
todosNutrientes = [minBound .. maxBound]

ordenarInsumos :: Catalogo -> [Insumo]
ordenarInsumos = sortOn (\i -> (insumoCostoKg i, insumoId i)) . Map.elems

-- | Recursion sobre insumos. Cada nodo elige los pasos del insumo actual y
--   aplica las tres podas antes de descender.
buscar :: Entorno -> [Insumo] -> Int -> Acumulado -> Mejor
       -> Either ErrorOptimizacion Mejor
buscar env insumos rest acc mejor0 = do
  let nodos = mejorNodos mejor0 + 1
  case optMaxNodos env of
    Just m | nodos > m -> Left (LimiteNodosExcedido m)
    _                  -> Right ()
  let mejor1 = mejor0 { mejorNodos = nodos }
  case insumos of
    [] ->
      if rest /= 0
        then Right mejor1
        else
          let pasos = acPasos acc
              res   = validarMezcla (optCatalogo env) (optLote env) (construirMezcla env pasos)
          in case resVeredicto res of
               Valida      -> Right (registrar (acCosto acc) pasos mejor1)
               Invalida _  -> Right mejor1
    (ins : resto) ->
      let (loC, hiC) = limitesPasos (optPaso env) ins
          lo = max loC 0
          hi = min hiC rest
          bucle k m
            | k < lo = Right m
            | otherwise =
                let rest' = rest - k
                    acc'  = acumularInsumo env ins k acc
                in if podaCapacidad (optPaso env) resto rest'
                     then bucle (k - 1) m
                     else if podaCosto env acc' resto rest' m
                       then bucle (k - 1) m
                       else if podaNutricional env acc' resto rest'
                         then bucle (k - 1) m
                         else case buscar env resto rest' acc' m of
                                Left err  -> Left err
                                Right m'  -> bucle (k - 1) m'
      in bucle hi mejor1

registrar :: Double -> Map.Map IdInsumo Int -> Mejor -> Mejor
registrar costo pasos mejor =
  case mejorCand mejor of
    Just (_, best) | costo >= best - epsCosto -> mejor
    _ -> mejor { mejorCand = Just (pasos, costo) }

-- ============================================================================
-- Poda 1: capacidad restante (maximos deben alcanzar, minimos no exceder)
-- ============================================================================

podaCapacidad :: Int -> [Insumo] -> Int -> Bool
podaCapacidad paso rest restante =
  let cotas = map (limitesPasos paso) rest
      mins  = sum (map fst cotas)
      maxs  = sum (map snd cotas)
  in restante < mins || restante > maxs

-- ============================================================================
-- Poda 2: cota inferior de costo
-- ============================================================================

podaCosto :: Entorno -> Acumulado -> [Insumo] -> Int -> Mejor -> Bool
podaCosto env acc rest restante mejor =
  case mejorCand mejor of
    Nothing -> False
    Just (_, best) ->
      case rest of
        [] -> acCosto acc >= best - epsCosto
        _  ->
          let minUnit = minimum [ costoPorPaso env i | i <- rest ]
              cota    = acCosto acc + fromIntegral restante * minUnit
          in cota >= best - epsCosto

-- ============================================================================
-- Poda 3: rangos nutricionales inalcanzables
-- ============================================================================

podaNutricional :: Entorno -> Acumulado -> [Insumo] -> Int -> Bool
podaNutricional env acc rest restante =
  any viola (Map.toList (loteRangos (optLote env)))
  where
    cotas = cotasRestantes rest
    viola (nut, rango) =
      let (minP, maxP) = Map.findWithDefault (0.0, 0.0) nut cotas
          actual       = Map.findWithDefault 0.0 nut (acAporte acc)
          fraccionRest = fromIntegral restante * optTamPaso env
          alcanzableMin = actual + fraccionRest * minP
          alcanzableMax = actual + fraccionRest * maxP
      in alcanzableMax < rangoMin rango - epsilon
        || maybe False (\mx -> alcanzableMin > mx + epsilon) (rangoMax rango)

-- | Cotas (minima, maxima) de aporte por paso para cada nutriente sobre los
--   insumos restantes. Es una relajacion segura: nunca descarta una mezcla
--   factible, solo ramas imposibles.
cotasRestantes :: [Insumo] -> Map.Map Nutriente (Double, Double)
cotasRestantes rest =
  Map.fromList [(nut, cotasDe nut) | nut <- todosNutrientes]
  where
    aporteDe ins nut = Map.findWithDefault 0.0 nut (insumoAporte ins)
    cotasDe nut = case rest of
      [] -> (0.0, 0.0)
      _  -> ( minimum [aporteDe i nut | i <- rest]
            , maximum [aporteDe i nut | i <- rest]
            )

-- ============================================================================
-- Utilidades de pasos enteros
-- ============================================================================

-- | Limites enteros de pasos para un insumo. Se redondea hacia dentro del
--   rango (techo para el minimo, piso para el maximo) para que toda asignacion
--   entera caiga dentro de [inclMin, inclMax].
limitesPasos :: Int -> Insumo -> (Int, Int)
limitesPasos paso ins =
  let total   = 100 `div` paso
      pct (Fraccion f) = f * 100.0
      tol     = 1e-7
      lo = acotar 0 total $
             ceiling ((pct (insumoInclMin ins) - tol) / fromIntegral paso)
      hi = acotar 0 total $
             floor ((pct (insumoInclMax ins) + tol) / fromIntegral paso)
  in (lo, hi)

acotar :: Int -> Int -> Int -> Int
acotar lo hi = max lo . min hi

acumularInsumo :: Entorno -> Insumo -> Int -> Acumulado -> Acumulado
acumularInsumo env ins k acc =
  let frac  = fromIntegral k * optTamPaso env
      CostoKg c = insumoCostoKg ins
      pasos'  = Map.insert (insumoId ins) k (acPasos acc)
      costo'  = acCosto acc + frac * c
      aporte' = Map.foldlWithKey'
                  (\a nut v -> Map.insertWith (+) nut (frac * v) a)
                  (acAporte acc)
                  (insumoAporte ins)
  in Acumulado pasos' costo' aporte'

costoPorPaso :: Entorno -> Insumo -> Double
costoPorPaso env ins =
  let CostoKg c = insumoCostoKg ins
  in optTamPaso env * c

construirMezcla :: Entorno -> Map.Map IdInsumo Int -> Mezcla
construirMezcla env pasos =
  Mezcla (Map.map (\k -> Fraccion (fromIntegral k * optTamPaso env)) pasos)

-- ============================================================================
-- Diagnostico (mezcla factible por pasos, aun si viola reglas)
-- ============================================================================

motivosDiagnostico :: Catalogo -> RequerimientoLote -> [MotivoInvalidez]
motivosDiagnostico cat lote =
  case resVeredicto (validarMezcla cat lote (mezclaFactible cat)) of
    Valida      -> []
    Invalida ms -> toList ms

-- | Construye una mezcla que respeta suma 1 e inclusiones (asigna minimos y
--   rellena con los insumos mas baratos). No garantiza reglas nutricionales.
mezclaFactible :: Catalogo -> Mezcla
mezclaFactible cat =
  let insumos = ordenarInsumos cat
      conMin  = foldl (\mp i -> Map.insert (insumoId i) (fracMin i) mp) Map.empty insumos
      sobra   = max 0.0 (1.0 - sumaMapa conMin)
      final   = rellenar insumos sobra conMin
  in Mezcla (Map.map (Fraccion . clamp01) final)
  where
    fracMin i = let Fraccion f = insumoInclMin i in f
    fracMax i = let Fraccion f = insumoInclMax i in f
    rellenar [] _ mp = mp
    rellenar (i : is) disp mp =
      let actual = Map.findWithDefault 0.0 (insumoId i) mp
          capa   = max 0.0 (fracMax i - actual)
          extra  = min disp capa
      in rellenar is (disp - extra) (Map.insertWith (+) (insumoId i) extra mp)

sumaMapa :: Map.Map k Double -> Double
sumaMapa = sum . Map.elems

clamp01 :: Double -> Double
clamp01 x = max 0.0 (min 1.0 x)
