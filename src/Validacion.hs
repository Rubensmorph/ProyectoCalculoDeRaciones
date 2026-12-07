module Validacion
  ( Regla
  , epsilon
  , aporteNutricional
  , costoPorKg
  , reglaSumaUnitaria
  , reglaInclusion
  , reglaNutrientes
  , reglaPresupuesto
  , reglasEstandar
  , validarCon
  , validarMezcla
  ) where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map

import Tipos

-- | Tolerancia usada en todas las comparaciones de punto flotante.
epsilon :: Double
epsilon = 1e-6

-- | Una regla observa el catalogo, el lote y la mezcla y emite motivos.
type Regla = Catalogo -> RequerimientoLote -> Mezcla -> [MotivoInvalidez]

-- | Aporte nutricional ponderado por fraccion. Insumos desconocidos se omiten
--   (reglaInclusion se encarga de reportarlos).
aporteNutricional :: Catalogo -> Mezcla -> Map.Map Nutriente Double
aporteNutricional cat (Mezcla fr) =
  Map.foldlWithKey' acumular aporteCero fr
  where
    aporteCero :: Map.Map Nutriente Double
    aporteCero = Map.fromList [(n, 0.0) | n <- [minBound .. maxBound]]

    acumular acc iid (Fraccion f) =
      case Map.lookup iid cat of
        Nothing  -> acc
        Just ins ->
          Map.foldlWithKey'
            (\a nut v -> Map.insertWith (+) nut (f * v) a)
            acc
            (insumoAporte ins)

-- | Costo por kilogramo de racion. Falla con 'InsumoDesconocido' si la mezcla
--   referencia un insumo ausente del catalogo.
costoPorKg :: Catalogo -> Mezcla -> Either MotivoInvalidez Double
costoPorKg cat (Mezcla fr) = ir (Map.toList fr) 0.0
  where
    ir :: [(IdInsumo, Fraccion)] -> Double -> Either MotivoInvalidez Double
    ir [] acc = Right acc
    ir ((iid, Fraccion f) : resto) acc =
      case Map.lookup iid cat of
        Nothing -> Left (InsumoDesconocido iid)
        Just ins ->
          let CostoKg c = insumoCostoKg ins
          in ir resto (acc + f * c)

-- | La suma de fracciones debe ser 1 dentro de epsilon.
reglaSumaUnitaria :: Regla
reglaSumaUnitaria _ _ (Mezcla fr) =
  let s = sum [f | Fraccion f <- Map.elems fr]
  in [SumaFraccionesInvalida s | abs (s - 1.0) > epsilon]

-- | Inclusiones por insumo: minimos y maximos. Tambien detecta IDs ajenos al
--   catalogo. Los insumos del catalogo ausentes de la mezcla se tratan como
--   fraccion 0, de modo que un minimo positivo se reporta.
reglaInclusion :: Regla
reglaInclusion cat _ (Mezcla fr) =
  concatMap revisarInsumo (Map.toList cat)
    ++ [InsumoDesconocido iid | iid <- Map.keys fr, not (Map.member iid cat)]
  where
    revisarInsumo :: (IdInsumo, Insumo) -> [MotivoInvalidez]
    revisarInsumo (iid, ins) =
      let Fraccion f  = Map.findWithDefault (Fraccion 0.0) iid fr
          Fraccion mn = insumoInclMin ins
          Fraccion mx = insumoInclMax ins
      in [InclusionBajoMinimo iid mn f | f < mn - epsilon]
        ++ [InclusionSobreMaximo iid mx f | f > mx + epsilon]

-- | Deficit y exceso por nutriente segun los rangos del lote.
reglaNutrientes :: Regla
reglaNutrientes cat lote mezcla =
  concatMap revisar (Map.toList (loteRangos lote))
  where
    aporte = aporteNutricional cat mezcla

    revisar :: (Nutriente, RangoNutricional) -> [MotivoInvalidez]
    revisar (nut, rango) =
      let v  = Map.findWithDefault 0.0 nut aporte
          mn = rangoMin rango
      in [DeficitNutricional nut mn v | v < mn - epsilon]
        ++ case rangoMax rango of
             Nothing -> []
             Just mx -> [ExcesoNutricional nut mx v | v > mx + epsilon]

-- | Costo diario del lote contra el presupuesto diario.
reglaPresupuesto :: Regla
reglaPresupuesto cat lote mezcla =
  case costoPorKg cat mezcla of
    Left _ -> []  -- el insumo desconocido lo reporta reglaInclusion
    Right ckg ->
      let dia  = ckg * loteConsumoKgCab lote * fromIntegral (loteCabezas lote)
          pres = lotePresupuestoDia lote
      in [SobreCostoPresupuesto pres dia | dia > pres + epsilon]

-- | Conjunto estandar de reglas, componible y extensible.
reglasEstandar :: [Regla]
reglasEstandar =
  [ reglaSumaUnitaria
  , reglaInclusion
  , reglaNutrientes
  , reglaPresupuesto
  ]

-- | Evaluacion acumulativa: todas las reglas aportan motivos.
validarCon :: [Regla] -> Catalogo -> RequerimientoLote -> Mezcla -> ResultadoEvaluacion
validarCon reglas cat lote mezcla =
  let aporte    = aporteNutricional cat mezcla
      costo     = either (const 0.0) id (costoPorKg cat mezcla)
      costoDia  = costo * loteConsumoKgCab lote * fromIntegral (loteCabezas lote)
      motivos   = concatMap (\r -> r cat lote mezcla) reglas
      veredicto = case motivos of
        []       -> Valida
        (x : xs) -> Invalida (x :| xs)
  in ResultadoEvaluacion
       { resMezcla       = mezcla
       , resAporte       = aporte
       , resCostoKg      = costo
       , resCostoLoteDia = costoDia
       , resVeredicto    = veredicto
       }

-- | Validacion con el conjunto estandar de reglas.
validarMezcla :: Catalogo -> RequerimientoLote -> Mezcla -> ResultadoEvaluacion
validarMezcla = validarCon reglasEstandar
