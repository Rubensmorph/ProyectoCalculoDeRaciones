{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Serializacion () where

import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Motor (Solicitud (..))
import Optimizador (ConfigOptimizador (..))
import ReporteDatos
import Tipos

-- ============================================================================
-- Identificadores y enumeraciones
-- ============================================================================

instance ToJSON IdInsumo where
  toJSON (IdInsumo t) = String t

instance ToJSON IdLote where
  toJSON (IdLote t) = String t

instance ToJSON IdEscenario where
  toJSON (IdEscenario t) = String t

instance FromJSON IdInsumo where
  parseJSON = withText "IdInsumo" (pure . IdInsumo)

instance FromJSON IdLote where
  parseJSON = withText "IdLote" (pure . IdLote)

instance FromJSON IdEscenario where
  parseJSON = withText "IdEscenario" (pure . IdEscenario)

instance ToJSON Nutriente where
  toJSON = String . codigoNutriente

instance FromJSON Nutriente where
  parseJSON = withText "Nutriente" $ \t ->
    case parseNutrienteTexto t of
      Just n  -> pure n
      Nothing -> fail ("nutriente desconocido: " ++ T.unpack t)

instance ToJSON Especie where
  toJSON = String . T.pack . show

instance FromJSON Especie where
  parseJSON = withText "Especie" $ \t ->
    case T.toLower (T.strip t) of
      "bovino"  -> pure Bovino
      "porcino" -> pure Porcino
      "avicola" -> pure Avicola
      "ovino"   -> pure Ovino
      "caprino" -> pure Caprino
      otro      -> fail ("especie desconocida: " ++ T.unpack otro)

instance ToJSON Etapa where
  toJSON = String . T.pack . show

instance FromJSON Etapa where
  parseJSON = withText "Etapa" $ \t ->
    case T.toLower (T.strip t) of
      "inicio"        -> pure Inicio
      "crecimiento"   -> pure Crecimiento
      "engorda"       -> pure Engorda
      "lactancia"     -> pure Lactancia
      "mantenimiento" -> pure Mantenimiento
      otro            -> fail ("etapa desconocida: " ++ T.unpack otro)

codigoNutriente :: Nutriente -> Text
codigoNutriente n = case n of
  Proteina -> "PC"
  Energia  -> "EM"
  Fibra    -> "FIB"
  Calcio   -> "CA"
  Fosforo  -> "P"

parseNutrienteTexto :: Text -> Maybe Nutriente
parseNutrienteTexto t =
  case T.toLower (T.strip t) of
    "pc"       -> Just Proteina
    "proteina" -> Just Proteina
    "em"       -> Just Energia
    "energia"  -> Just Energia
    "fib"      -> Just Fibra
    "fibra"    -> Just Fibra
    "ca"       -> Just Calcio
    "calcio"   -> Just Calcio
    "p"        -> Just Fosforo
    "fosforo"  -> Just Fosforo
    _          -> Nothing

-- ============================================================================
-- Motivos de invalidez (salida)
-- ============================================================================

instance ToJSON MotivoInvalidez where
  toJSON m = object $ case m of
    DeficitNutricional nut mn ap ->
      [ "tipo" .= ("deficit_nutricional" :: Text)
      , "nutriente" .= nut, "minimo" .= mn, "aportado" .= ap
      ]
    ExcesoNutricional nut mx ap ->
      [ "tipo" .= ("exceso_nutricional" :: Text)
      , "nutriente" .= nut, "maximo" .= mx, "aportado" .= ap
      ]
    InclusionSobreMaximo iid mx us ->
      [ "tipo" .= ("inclusion_sobre_maximo" :: Text)
      , "insumo" .= iid, "maximo" .= mx, "usado" .= us
      ]
    InclusionBajoMinimo iid mn us ->
      [ "tipo" .= ("inclusion_bajo_minimo" :: Text)
      , "insumo" .= iid, "minimo" .= mn, "usado" .= us
      ]
    SumaFraccionesInvalida s ->
      [ "tipo" .= ("suma_fracciones_invalida" :: Text), "suma" .= s ]
    InsumoDesconocido iid ->
      [ "tipo" .= ("insumo_desconocido" :: Text), "insumo" .= iid ]
    SobreCostoPresupuesto pres costo ->
      [ "tipo" .= ("sobrecosto_presupuesto" :: Text)
      , "presupuesto" .= pres, "costo" .= costo
      ]
    CapacidadInsuficiente s ->
      [ "tipo" .= ("capacidad_insuficiente" :: Text), "suma_maximos" .= s ]
    MinimosIncompatibles s ->
      [ "tipo" .= ("minimos_incompatibles" :: Text), "suma_minimos" .= s ]

-- ============================================================================
-- Reporte estructurado (salida)
-- ============================================================================

instance ToJSON EstadoFila where
  toJSON e = String $ case e of
    FilaValida     -> "valida"
    FilaInfactible -> "infactible"

instance ToJSON FilaEscenario where
  toJSON f = object
    [ "escenario"    .= feEscenario f
    , "estado"       .= feEstado f
    , "costoKg"      .= feCostoKg f
    , "costoLoteDia" .= feCostoLoteDia f
    , "deltaVsBase"  .= feDeltaVsBase f
    , "mezcla"       .= [ object ["insumo" .= i, "fraccion" .= fr]
                        | (i, fr) <- feMezcla f ]
    , "motivos"      .= feMotivos f
    ]

instance ToJSON ReporteLote where
  toJSON r = object
    [ "lote"  .= rlLote r
    , "filas" .= rlFilas r
    ]

-- ============================================================================
-- Entrada (lectura JSON)
-- ============================================================================

instance FromJSON RangoNutricional where
  parseJSON = withObject "RangoNutricional" $ \o ->
    RangoNutricional <$> o .: "min" <*> o .:? "max"

instance FromJSON Insumo where
  parseJSON = withObject "Insumo" $ \o -> do
    iid   <- o .: "id"
    nom   <- o .: "nombre"
    costo <- o .: "costoKg"
    ap    <- o .: "aporte" >>= parseAporte
    mn    <- o .: "inclMin" :: Parser Double
    mx    <- o .: "inclMax" :: Parser Double
    if mn < 0 || mn > 1 || mx < 0 || mx > 1 || mn > mx
      then fail "fracciones de inclusion fuera de [0,1] o invertidas"
      else pure (Insumo iid nom (CostoKg costo) ap (Fraccion mn) (Fraccion mx))

instance FromJSON RequerimientoLote where
  parseJSON = withObject "RequerimientoLote" $ \o ->
    RequerimientoLote
      <$> o .: "loteId"
      <*> o .: "especie"
      <*> o .: "etapa"
      <*> o .: "cabezas"
      <*> o .: "consumoKgCab"
      <*> o .: "dias"
      <*> o .: "presupuestoDia"
      <*> (o .: "rangos" >>= parseRangos)

instance FromJSON Ajuste where
  parseJSON = withObject "Ajuste" $ \o -> do
    tipo <- o .: "tipo" :: Parser Text
    case T.toLower (T.strip tipo) of
      "factor_costo" -> do
        obj <- o .: "objetivo" :: Parser Text
        FactorCosto (parseObjetivo obj) <$> o .: "valor"
      "excluir_insumo" -> do
        obj <- o .: "objetivo" :: Parser Text
        pure (ExcluirInsumo (IdInsumo obj))
      "tope_inclusion" -> do
        obj <- o .: "objetivo" :: Parser Text
        v   <- o .: "valor" :: Parser Double
        if v < 0 || v > 100
          then fail "tope_inclusion debe estar en [0,100]"
          else pure (TopeInclusion (IdInsumo obj) (Fraccion (v / 100.0)))
      "factor_presupuesto" -> do
        obj <- o .: "objetivo" :: Parser Text
        FactorPresupuesto (parseObjetivo obj) <$> o .: "valor"
      "factor_requerimiento" -> do
        obj <- o .: "objetivo" :: Parser Text
        case parseNutrienteTexto obj of
          Just n  -> FactorRequerimiento n <$> o .: "valor"
          Nothing -> fail ("nutriente desconocido: " ++ T.unpack obj)
      otro -> fail ("tipo_ajuste desconocido: " ++ T.unpack otro)

instance FromJSON Escenario where
  parseJSON = withObject "Escenario" $ \o ->
    Escenario
      <$> o .: "id"
      <*> o .: "descripcion"
      <*> (fromMaybe [] <$> o .:? "ajustes")

instance FromJSON ConfigOptimizador where
  parseJSON = withObject "ConfigOptimizador" $ \o ->
    ConfigOptimizador <$> o .: "pasoPct" <*> o .:? "maxNodos"

instance FromJSON Entrada where
  parseJSON = withObject "Entrada" $ \o -> do
    insumos   <- o .: "catalogo"
    let cat = Map.fromList [(insumoId i, i) | i <- insumos]
    if Map.size cat /= length insumos
      then fail "ids de insumo duplicados en el catalogo"
      else Entrada cat
             <$> o .: "lotes"
             <*> o .: "escenarios"

instance FromJSON Solicitud where
  parseJSON = withObject "Solicitud" $ \o ->
    Solicitud <$> o .: "entrada" <*> o .: "config"

-- ============================================================================
-- Utilidades de lectura
-- ============================================================================

parseObjetivo :: Text -> Objetivo
parseObjetivo t
  | T.strip t == "*" = Todos
  | otherwise        = Solo t

parseAporte :: Value -> Parser (Map.Map Nutriente Double)
parseAporte v = do
  m <- parseJSON v :: Parser (Map.Map Text Double)
  Map.fromList <$> traverse paso (Map.toList m)
  where
    paso (k, x) = case parseNutrienteTexto k of
      Just n  -> pure (n, x)
      Nothing -> fail ("nutriente desconocido: " ++ T.unpack k)

parseRangos :: Value -> Parser (Map.Map Nutriente RangoNutricional)
parseRangos v = do
  m <- parseJSON v :: Parser (Map.Map Text RangoNutricional)
  Map.fromList <$> traverse paso (Map.toList m)
  where
    paso (k, r) = case parseNutrienteTexto k of
      Just n  -> pure (n, r)
      Nothing -> fail ("nutriente desconocido: " ++ T.unpack k)
