{-# LANGUAGE OverloadedStrings #-}

module Reporte
  ( renderRacion
  , renderMotivo
  , renderDiagnostico
  , renderComparativa
  , renderReporteLote
  , renderErroresParseo
  , formatoMXN
  ) where

import Data.List.NonEmpty (NonEmpty, toList)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Text.Printf (printf)

import ReporteDatos (EstadoFila (..), FilaEscenario (..), ReporteLote (..))
import Tipos

-- ============================================================================
-- Formato numerico
-- ============================================================================

num2 :: Double -> Text
num2 x = T.pack (printf "%.2f" x)

pct :: Double -> Text
pct f = num2 (f * 100.0) <> "%"

formatoMXN :: Double -> Text
formatoMXN x = "$" <> num2 x <> " MXN"

-- ============================================================================
-- Identificadores y enums
-- ============================================================================

textoInsumo :: IdInsumo -> Text
textoInsumo (IdInsumo t) = t

textoLote :: IdLote -> Text
textoLote (IdLote t) = t

textoEscenario :: IdEscenario -> Text
textoEscenario (IdEscenario t) = t

nombreNutriente :: Nutriente -> Text
nombreNutriente n = case n of
  Proteina -> "proteina"
  Energia  -> "energia"
  Fibra    -> "fibra"
  Calcio   -> "calcio"
  Fosforo  -> "fosforo"

nombreFuente :: FuenteCsv -> Text
nombreFuente f = case f of
  FuenteInsumos    -> "insumos.csv"
  FuenteLotes      -> "lotes.csv"
  FuenteEscenarios -> "escenarios.csv"

-- ============================================================================
-- Motivos y diagnosticos
-- ============================================================================

renderMotivo :: MotivoInvalidez -> Text
renderMotivo m = case m of
  DeficitNutricional nut mn ap ->
    "Deficit de " <> nombreNutriente nut <> ": minimo " <> num2 mn
      <> ", aportado " <> num2 ap
  ExcesoNutricional nut mx ap ->
    "Exceso de " <> nombreNutriente nut <> ": maximo " <> num2 mx
      <> ", aportado " <> num2 ap
  InclusionSobreMaximo iid mx us ->
    "Inclusion de " <> textoInsumo iid <> " sobre maximo: max " <> pct mx
      <> ", usado " <> pct us
  InclusionBajoMinimo iid mn us ->
    "Inclusion de " <> textoInsumo iid <> " bajo minimo: min " <> pct mn
      <> ", usado " <> pct us
  SumaFraccionesInvalida s ->
    "Suma de fracciones invalida: " <> num2 s
  InsumoDesconocido iid ->
    "Insumo desconocido: " <> textoInsumo iid
  SobreCostoPresupuesto pres costo ->
    "Sobrecosto: presupuesto/dia " <> formatoMXN pres
      <> ", costo/dia " <> formatoMXN costo
  CapacidadInsuficiente s ->
    "Capacidad insuficiente: suma de maximos " <> pct s
  MinimosIncompatibles s ->
    "Minimos incompatibles: suma de minimos " <> pct s

renderDiagnostico :: NonEmpty MotivoInvalidez -> Text
renderDiagnostico ms =
  T.intercalate "\n" ["  - " <> renderMotivo m | m <- toList ms]

-- ============================================================================
-- Resultados
-- ============================================================================

lineaMezcla :: (IdInsumo, Fraccion) -> Text
lineaMezcla (iid, Fraccion f) = "  " <> textoInsumo iid <> ": " <> pct f

lineaAporte :: (Nutriente, Double) -> Text
lineaAporte (nut, v) = nombreNutriente nut <> "=" <> num2 v

veredictoTexto :: Veredicto -> [Text]
veredictoTexto v = case v of
  Valida      -> ["  Veredicto: VALIDA"]
  Invalida ms ->
    ["  Veredicto: INVALIDA (" <> T.pack (show (length (toList ms))) <> " motivos)"]
      ++ [renderDiagnostico ms]

renderRacion :: RequerimientoLote -> ResultadoEvaluacion -> Text
renderRacion lote res =
  T.unlines $
    [ "Lote " <> textoLote (loteId lote)
        <> " (" <> T.pack (show (loteEspecie lote))
        <> ", " <> T.pack (show (loteEtapa lote)) <> ")"
    , "  Mezcla:"
    ]
    ++ map lineaMezcla (Map.toList (fracciones (resMezcla res)))
    ++ [ "  Aportes: " <> T.intercalate " | " (map lineaAporte (Map.toList (resAporte res)))
       , "  Costo: " <> formatoMXN (resCostoKg res) <> "/kg | "
           <> formatoMXN (resCostoLoteDia res) <> "/dia"
       ]
    ++ veredictoTexto (resVeredicto res)

renderErrorOptimizacion :: ErrorOptimizacion -> Text
renderErrorOptimizacion e = case e of
  SinInsumosDisponibles    -> "Sin insumos disponibles."
  Infactible ms            -> "Infactible:\n" <> renderDiagnostico ms
  LimiteNodosExcedido n    -> "Limite de nodos excedido: " <> T.pack (show n)
  ConfiguracionInvalida n  -> "Configuracion invalida: paso " <> T.pack (show n)
                                <> " no divide 100."

renderResultadoEscenario :: RequerimientoLote -> ResultadoEscenario -> Text
renderResultadoEscenario lote re =
  case reResultado re of
    Left err -> "  [" <> textoEscenario (escId (reEscenario re)) <> "] "
                  <> renderErrorOptimizacion err
    Right res -> renderRacion lote res

renderComparativa :: Comparativa -> Text
renderComparativa cmp =
  let lote = cmpLote cmp
      base = cmpBase cmp
  in T.unlines $
       [ "=== Comparativa lote " <> textoLote (loteId lote) <> " ==="
       , "Base:"
       , renderResultadoEscenario lote base
       ]
       ++ concatMap (renderEscenario lote base) (cmpEscenarios cmp)

renderEscenario :: RequerimientoLote -> ResultadoEscenario -> ResultadoEscenario -> [Text]
renderEscenario lote base esc =
  let deltaTxt = case deltaLocal esc base of
        Nothing -> "sin comparacion de costo"
        Just d  -> "delta vs base: " <> formatoMXN d <> "/dia"
  in [ "Escenario " <> textoEscenario (escId (reEscenario esc)) <> ": " <> deltaTxt
     , renderResultadoEscenario lote esc
     ]

deltaLocal :: ResultadoEscenario -> ResultadoEscenario -> Maybe Double
deltaLocal a b =
  case (reResultado a, reResultado b) of
    (Right x, Right y) -> Just (resCostoLoteDia x - resCostoLoteDia y)
    _                  -> Nothing

-- ============================================================================
-- Reporte estructurado (fase GUI)
-- ============================================================================

renderReporteLote :: ReporteLote -> Text
renderReporteLote rl =
  T.unlines $
    ("=== Reporte lote " <> textLote rl <> " ===")
      : concatMap renderFila (rlFilas rl)
  where
    textLote l = textoLote (rlLote l)

renderFila :: FilaEscenario -> [Text]
renderFila f =
  [ "Escenario " <> textoEscenario (feEscenario f) <> ": " <> estadoTxt (feEstado f) ]
    ++ costoLineas
    ++ mezclaLineas
    ++ motivoLineas
  where
    estadoTxt e = case e of
      FilaValida     -> "valida"
      FilaInfactible -> "infactible"

    costoLineas = case (feCostoKg f, feCostoLoteDia f) of
      (Just kg, Just dia) ->
        [ "  Costo: " <> formatoMXN kg <> "/kg | " <> formatoMXN dia <> "/dia" ]
          ++ deltaLinea (feDeltaVsBase f)
      _ -> []

    deltaLinea md = case md of
      Nothing -> []
      Just d  -> [ "  Delta vs base: " <> formatoMXN d <> "/dia" ]

    mezclaLineas
      | null (feMezcla f) = []
      | otherwise =
          "  Mezcla:"
            : [ "    " <> textoInsumo iid <> ": " <> pct fr
              | (iid, fr) <- feMezcla f ]

    motivoLineas = case feMotivos f of
      [] -> []
      ms -> "  Motivos:" : ["    - " <> renderMotivo m | m <- ms]


-- ============================================================================
-- Errores de parseo
-- ============================================================================

renderErrorParseo :: ErrorParseo -> Text
renderErrorParseo e = case e of
  ArchivoNoLegible f det ->
    nombreFuente f <> ": archivo no legible (" <> det <> ")"
  ArchivoSinDatos f ->
    nombreFuente f <> ": sin datos"
  EncabezadoInvalido f esp hall ->
    nombreFuente f <> ": encabezado invalido; esperado ["
      <> T.intercalate "," esp <> "], hallado ["
      <> T.intercalate "," hall <> "]"
  NumeroColumnasInvalido f linea esp hall ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ": columnas esperadas "
      <> T.pack (show esp) <> ", halladas " <> T.pack (show hall)
  CampoNoNumerico f linea col val ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ", columna " <> col
      <> ": valor no numerico '" <> val <> "'"
  ValorFueraDeRango f linea col v ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ", columna " <> col
      <> ": valor fuera de rango " <> num2 v
  EnumeracionDesconocida f linea col val ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ", columna " <> col
      <> ": valor desconocido '" <> val <> "'"
  RangoInvertido f linea nut ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ": rango invertido de "
      <> nombreNutriente nut
  IdDuplicado f linea ident ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ": id duplicado '"
      <> ident <> "'"
  ReferenciaInexistente f linea ident ->
    nombreFuente f <> " linea " <> T.pack (show linea) <> ": referencia inexistente '"
      <> ident <> "'"

renderErroresParseo :: [ErrorParseo] -> Text
renderErroresParseo errs =
  T.unlines (("Errores de lectura (" <> T.pack (show (length errs)) <> "):")
              : ["  - " <> renderErrorParseo e | e <- errs])
