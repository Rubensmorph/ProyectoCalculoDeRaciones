{-# LANGUAGE OverloadedStrings #-}

module Escenarios
  ( Contexto (..)
  , Transformacion
  , aplicarAjuste
  , componerAjustes
  , escenarioBase
  , simular
  , compararEscenarios
  , simularLotes
  , deltaCosto
  , rankingPorCosto
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map

import Optimizador (ConfigOptimizador, optimizar)
import Tipos

-- | Contexto inmutable sobre el que actua cada ajuste.
data Contexto = Contexto
  { ctxCatalogo :: Catalogo
  , ctxLote     :: RequerimientoLote
  } deriving (Eq, Show)

type Transformacion = Contexto -> Contexto

-- | Un ajuste es una transformacion pura y total del contexto.
aplicarAjuste :: Ajuste -> Transformacion
aplicarAjuste ajuste ctx = case ajuste of
  FactorCosto obj k ->
    ctx { ctxCatalogo = Map.map (escalaCosto obj k) (ctxCatalogo ctx) }
  ExcluirInsumo iid ->
    ctx { ctxCatalogo = Map.delete iid (ctxCatalogo ctx) }
  TopeInclusion iid f ->
    ctx { ctxCatalogo = Map.adjust (limitaInclusion f) iid (ctxCatalogo ctx) }
  FactorPresupuesto obj k ->
    ctx { ctxLote = escalaPresupuesto obj k (ctxLote ctx) }
  FactorRequerimiento nut k ->
    ctx { ctxLote = escalaRequerimiento nut k (ctxLote ctx) }
  where
    escalaCosto obj k ins =
      let IdInsumo t = insumoId ins
      in case obj of
           Todos    -> conCosto k ins
           Solo ref | ref == t -> conCosto k ins
           _        -> ins

    conCosto k ins =
      let CostoKg c = insumoCostoKg ins
      in ins { insumoCostoKg = CostoKg (c * k) }

    limitaInclusion (Fraccion f) ins =
      let Fraccion mx = insumoInclMax ins
      in ins { insumoInclMax = Fraccion (min mx f) }

escalaPresupuesto :: Objetivo -> Double -> RequerimientoLote -> RequerimientoLote
escalaPresupuesto obj k lote =
  let IdLote t = loteId lote
      aplica = case obj of
        Todos                 -> True
        Solo ref              -> ref == t
  in if aplica
       then lote { lotePresupuestoDia = lotePresupuestoDia lote * k }
       else lote

escalaRequerimiento :: Nutriente -> Double -> RequerimientoLote -> RequerimientoLote
escalaRequerimiento nut k lote =
  lote { loteRangos =
           Map.adjust (\rg -> rg { rangoMin = rangoMin rg * k }) nut (loteRangos lote)
       }

-- | Composicion de ajustes: el ultimo de la lista se aplica primero.
componerAjustes :: [Ajuste] -> Transformacion
componerAjustes = foldr (.) id . map aplicarAjuste

-- | Escenario identidad, usado como referencia de comparacion.
escenarioBase :: Escenario
escenarioBase = Escenario (IdEscenario "base") "Base (sin ajustes)" []

-- | Simula un escenario completo sobre el catalogo y lote dados.
simular :: ConfigOptimizador -> Catalogo -> RequerimientoLote -> Escenario
        -> ResultadoEscenario
simular cfg cat lote esc =
  let ctx = componerAjustes (escAjustes esc) (Contexto cat lote)
  in ResultadoEscenario esc (optimizar cfg (ctxCatalogo ctx) (ctxLote ctx))

-- | Compara el escenario base contra una lista de escenarios.
compararEscenarios :: ConfigOptimizador -> Catalogo -> RequerimientoLote
                   -> [Escenario] -> Comparativa
compararEscenarios cfg cat lote escs =
  Comparativa
    { cmpLote       = lote
    , cmpBase       = simular cfg cat lote escenarioBase
    , cmpEscenarios = map (simular cfg cat lote) escs
    }

-- | Simula todos los lotes de una entrada con todos sus escenarios.
simularLotes :: ConfigOptimizador -> Entrada -> [Comparativa]
simularLotes cfg ent =
  map (\lote -> compararEscenarios cfg (entCatalogo ent) lote (entEscenarios ent))
      (entLotes ent)

-- | Diferencia de costo diario (primero menos segundo) si ambos son validos.
deltaCosto :: ResultadoEscenario -> ResultadoEscenario -> Maybe Double
deltaCosto a b =
  case (reResultado a, reResultado b) of
    (Right x, Right y) -> Just (resCostoLoteDia x - resCostoLoteDia y)
    _                  -> Nothing

-- | Ordena base y escenarios por costo diario ascendente; los infactibles
--   quedan al final.
rankingPorCosto :: Comparativa -> [ResultadoEscenario]
rankingPorCosto cmp =
  sortOn clave (cmpBase cmp : cmpEscenarios cmp)
  where
    clave r = case reResultado r of
      Right x -> (0 :: Int, resCostoLoteDia x)
      Left _  -> (1, 0.0)
