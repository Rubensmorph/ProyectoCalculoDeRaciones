{-# LANGUAGE OverloadedStrings #-}

module Parser
  ( dividirLinea
  , leerDouble
  , parsearInsumos
  , parsearLotes
  , parsearEscenarios
  , leerFuente
  , cargarEntrada
  ) where

import Control.Exception (IOException, try)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Read as TR
import System.IO (IOMode (ReadMode), hSetEncoding, utf8, withFile)

import Tipos

-- ============================================================================
-- Utilidades puras de parseo
-- ============================================================================

dividirLinea :: Text -> [Text]
dividirLinea = map T.strip . T.splitOn "," . T.stripEnd

leerDouble :: FuenteCsv -> Int -> Text -> Text -> Either ErrorParseo Double
leerDouble fuente linea col raw =
  case TR.double (T.strip raw) of
    Right (val, resto)
      | T.null resto && not (isNaN val) && not (isInfinite val) -> Right val
    _ -> Left (CampoNoNumerico fuente linea col raw)

leerInt :: FuenteCsv -> Int -> Text -> Text -> Either ErrorParseo Int
leerInt fuente linea col raw =
  case TR.decimal (T.strip raw) of
    Right (val, resto) | T.null resto -> Right val
    _ -> Left (CampoNoNumerico fuente linea col raw)

leerTextoNoVacio :: FuenteCsv -> Int -> Text -> Text -> Either ErrorParseo Text
leerTextoNoVacio fuente linea col raw =
  let t = T.strip raw
  in if T.null t
       then Left (CampoNoNumerico fuente linea col raw)
       else Right t

lineasNumeradas :: Text -> [(Int, Text)]
lineasNumeradas txt =
  filter (not . T.null . T.strip . snd) (zip [1 ..] (T.lines txt))

validarEncabezado :: FuenteCsv -> [Text] -> Text -> Either [ErrorParseo] [(Int, Text)]
validarEncabezado fuente esperado txt =
  case lineasNumeradas txt of
    [] -> Left [ArchivoSinDatos fuente]
    ((_, hdr) : resto) ->
      let cols = dividirLinea hdr
      in if cols /= esperado
           then Left [EncabezadoInvalido fuente esperado cols]
           else if null resto
                  then Left [ArchivoSinDatos fuente]
                  else Right resto

-- ============================================================================
-- Parseo puro de insumos.csv
-- ============================================================================

encabezadoInsumos :: [Text]
encabezadoInsumos =
  [ "id", "nombre", "costo_kg", "proteina_pct", "energia_mcal_kg"
  , "fibra_pct", "calcio_pct", "fosforo_pct", "incl_min_pct", "incl_max_pct"
  ]

parsearInsumos :: Text -> Either [ErrorParseo] Catalogo
parsearInsumos txt = do
  filas <- validarEncabezado FuenteInsumos encabezadoInsumos txt
  let (errs, insumos) = partitionEithers (map parsearFilaInsumo filas)
      (errsDup, catalogo) = detectarDuplicadosInsumo insumos
      todosErrs = errs ++ errsDup
  if null todosErrs
    then Right catalogo
    else Left todosErrs

parsearFilaInsumo :: (Int, Text) -> Either ErrorParseo (Int, Insumo)
parsearFilaInsumo (linea, raw) =
  case dividirLinea raw of
    [cId, cNombre, cCosto, cPc, cEm, cFib, cCa, cP, cMin, cMax] -> do
      iid <- leerTextoNoVacio FuenteInsumos linea "id" cId
      nom <- leerTextoNoVacio FuenteInsumos linea "nombre" cNombre
      costo <- leerDouble FuenteInsumos linea "costo_kg" cCosto
      if costo <= 0
        then Left (ValorFueraDeRango FuenteInsumos linea "costo_kg" costo)
        else pure ()
      pc  <- leerPct linea "proteina_pct" cPc
      em  <- leerNoNeg linea "energia_mcal_kg" cEm
      fib <- leerPct linea "fibra_pct" cFib
      ca  <- leerPct linea "calcio_pct" cCa
      p   <- leerPct linea "fosforo_pct" cP
      iMinPct <- leerPct linea "incl_min_pct" cMin
      iMaxPct <- leerPct linea "incl_max_pct" cMax
      if iMinPct > iMaxPct
        then Left (ValorFueraDeRango FuenteInsumos linea "incl_max_pct" iMaxPct)
        else pure ()
      fMin <- case mkFraccion (iMinPct / 100.0) of
                Just f  -> Right f
                Nothing -> Left (ValorFueraDeRango FuenteInsumos linea "incl_min_pct" iMinPct)
      fMax <- case mkFraccion (iMaxPct / 100.0) of
                Just f  -> Right f
                Nothing -> Left (ValorFueraDeRango FuenteInsumos linea "incl_max_pct" iMaxPct)
      let aporte = Map.fromList
            [ (Proteina, pc)
            , (Energia, em)
            , (Fibra, fib)
            , (Calcio, ca)
            , (Fosforo, p)
            ]
      Right (linea, Insumo (IdInsumo iid) nom (CostoKg costo) aporte fMin fMax)
    cols -> Left (NumeroColumnasInvalido FuenteInsumos linea 10 (length cols))
  where
    leerPct l col v = do
      x <- leerDouble FuenteInsumos l col v
      if x < 0 || x > 100
        then Left (ValorFueraDeRango FuenteInsumos l col x)
        else Right x
    leerNoNeg l col v = do
      x <- leerDouble FuenteInsumos l col v
      if x < 0
        then Left (ValorFueraDeRango FuenteInsumos l col x)
        else Right x

detectarDuplicadosInsumo :: [(Int, Insumo)] -> ([ErrorParseo], Catalogo)
detectarDuplicadosInsumo = foldr step ([], Map.empty) . reverse
  where
    step (linea, ins) (errs, acc) =
      let iid@(IdInsumo txtId) = insumoId ins
      in if Map.member iid acc
           then (errs ++ [IdDuplicado FuenteInsumos linea txtId], acc)
           else (errs, Map.insert iid ins acc)

-- ============================================================================
-- Parseo puro de lotes.csv
-- ============================================================================

encabezadoLotes :: [Text]
encabezadoLotes =
  [ "lote_id", "especie", "etapa", "cabezas", "consumo_kg_cabeza_dia"
  , "dias", "presupuesto_dia", "pc_min", "pc_max", "em_min", "em_max"
  , "fibra_min", "fibra_max", "ca_min", "ca_max", "p_min", "p_max"
  ]

parsearLotes :: Text -> Either [ErrorParseo] [RequerimientoLote]
parsearLotes txt = do
  filas <- validarEncabezado FuenteLotes encabezadoLotes txt
  let (errs, lotes) = partitionEithers (map parsearFilaLote filas)
      errsDup = detectarDuplicadosLote lotes
      todosErrs = errs ++ errsDup
  if null todosErrs
    then Right (map snd lotes)
    else Left todosErrs

parsearEspecie :: Int -> Text -> Either ErrorParseo Especie
parsearEspecie linea raw = case T.strip raw of
  "Bovino"  -> Right Bovino
  "Porcino" -> Right Porcino
  "Avicola" -> Right Avicola
  "Ovino"   -> Right Ovino
  "Caprino" -> Right Caprino
  otro      -> Left (EnumeracionDesconocida FuenteLotes linea "especie" otro)

parsearEtapa :: Int -> Text -> Either ErrorParseo Etapa
parsearEtapa linea raw = case T.strip raw of
  "Inicio"        -> Right Inicio
  "Crecimiento"   -> Right Crecimiento
  "Engorda"       -> Right Engorda
  "Lactancia"     -> Right Lactancia
  "Mantenimiento" -> Right Mantenimiento
  otro            -> Left (EnumeracionDesconocida FuenteLotes linea "etapa" otro)

parsearFilaLote :: (Int, Text) -> Either ErrorParseo (Int, RequerimientoLote)
parsearFilaLote (linea, raw) =
  case dividirLinea raw of
    [ cId, cEsp, cEtapa, cCab, cCons, cDias, cPres
      , cPcMin, cPcMax, cEmMin, cEmMax, cFibMin, cFibMax
      , cCaMin, cCaMax, cPMin, cPMax ] -> do
      lid     <- leerTextoNoVacio FuenteLotes linea "lote_id" cId
      especie <- parsearEspecie linea cEsp
      etapa   <- parsearEtapa linea cEtapa
      cabezas <- leerInt FuenteLotes linea "cabezas" cCab
      if cabezas <= 0
        then Left (ValorFueraDeRango FuenteLotes linea "cabezas" (fromIntegral cabezas))
        else pure ()
      consumo <- leerDouble FuenteLotes linea "consumo_kg_cabeza_dia" cCons
      if consumo <= 0
        then Left (ValorFueraDeRango FuenteLotes linea "consumo_kg_cabeza_dia" consumo)
        else pure ()
      dias    <- leerInt FuenteLotes linea "dias" cDias
      if dias <= 0
        then Left (ValorFueraDeRango FuenteLotes linea "dias" (fromIntegral dias))
        else pure ()
      pres    <- leerDouble FuenteLotes linea "presupuesto_dia" cPres
      if pres < 0
        then Left (ValorFueraDeRango FuenteLotes linea "presupuesto_dia" pres)
        else pure ()
      rPc  <- parsearRango linea Proteina "pc_min" "pc_max" cPcMin cPcMax
      rEm  <- parsearRango linea Energia "em_min" "em_max" cEmMin cEmMax
      rFib <- parsearRango linea Fibra "fibra_min" "fibra_max" cFibMin cFibMax
      rCa  <- parsearRango linea Calcio "ca_min" "ca_max" cCaMin cCaMax
      rP   <- parsearRango linea Fosforo "p_min" "p_max" cPMin cPMax
      let rangos = Map.fromList
            [ (Proteina, rPc)
            , (Energia, rEm)
            , (Fibra, rFib)
            , (Calcio, rCa)
            , (Fosforo, rP)
            ]
      Right (linea, RequerimientoLote (IdLote lid) especie etapa cabezas consumo dias pres rangos)
    cols -> Left (NumeroColumnasInvalido FuenteLotes linea 17 (length cols))

parsearRango :: Int -> Nutriente -> Text -> Text -> Text -> Text -> Either ErrorParseo RangoNutricional
parsearRango linea nut colMin colMax rawMin rawMax = do
  vMin <- leerDouble FuenteLotes linea colMin rawMin
  if vMin < 0
    then Left (ValorFueraDeRango FuenteLotes linea colMin vMin)
    else pure ()
  vMax <- if T.null (T.strip rawMax)
            then Right Nothing
            else do
              m <- leerDouble FuenteLotes linea colMax rawMax
              if m < 0
                then Left (ValorFueraDeRango FuenteLotes linea colMax m)
                else Right (Just m)
  case vMax of
    Just m | vMin > m -> Left (RangoInvertido FuenteLotes linea nut)
    _                 -> Right (RangoNutricional vMin vMax)

detectarDuplicadosLote :: [(Int, RequerimientoLote)] -> [ErrorParseo]
detectarDuplicadosLote = fst . foldl step ([], Set.empty)
  where
    step (errs, vistos) (linea, lote) =
      let lid@(IdLote txtId) = loteId lote
      in if Set.member lid vistos
           then (errs ++ [IdDuplicado FuenteLotes linea txtId], vistos)
           else (errs, Set.insert lid vistos)

-- ============================================================================
-- Parseo puro de escenarios.csv
-- ============================================================================

encabezadoEscenarios :: [Text]
encabezadoEscenarios = ["escenario_id", "orden", "tipo_ajuste", "objetivo", "valor"]

parsearEscenarios :: Catalogo -> [RequerimientoLote] -> Text -> Either [ErrorParseo] [Escenario]
parsearEscenarios catalogo lotes txt = do
  filas <- validarEncabezado FuenteEscenarios encabezadoEscenarios txt
  let loteIds = Set.fromList (map loteId lotes)
      (errs, registros) = partitionEithers (map (parsearFilaEscenario catalogo loteIds) filas)
      errsOrdenDup = detectarOrdenDuplicado registros
      todosErrs = errs ++ errsOrdenDup
  if null todosErrs
    then Right (agruparEscenarios registros)
    else Left todosErrs

data FilaEscenarioRaw = FilaEscenarioRaw
  { ferLinea  :: Int
  , ferId     :: IdEscenario
  , ferOrden  :: Int
  , ferAjuste :: Ajuste
  }

parsearFilaEscenario :: Catalogo -> Set.Set IdLote -> (Int, Text) -> Either ErrorParseo FilaEscenarioRaw
parsearFilaEscenario catalogo loteIds (linea, raw) =
  case dividirLinea raw of
    [cEscId, cOrden, cTipo, cObj, cVal] -> do
      eid   <- leerTextoNoVacio FuenteEscenarios linea "escenario_id" cEscId
      orden <- leerInt FuenteEscenarios linea "orden" cOrden
      if orden < 1
        then Left (ValorFueraDeRango FuenteEscenarios linea "orden" (fromIntegral orden))
        else pure ()
      ajuste <- parsearAjuste catalogo loteIds linea (T.strip cTipo) (T.strip cObj) cVal
      Right (FilaEscenarioRaw linea (IdEscenario eid) orden ajuste)
    cols -> Left (NumeroColumnasInvalido FuenteEscenarios linea 5 (length cols))

parsearAjuste :: Catalogo -> Set.Set IdLote -> Int -> Text -> Text -> Text -> Either ErrorParseo Ajuste
parsearAjuste catalogo loteIds linea tipo obj rawVal = case tipo of
  "factor_costo" -> do
    ob <- parsearObjetivoInsumo obj
    v  <- leerDouble FuenteEscenarios linea "valor" rawVal
    if v <= 0
      then Left (ValorFueraDeRango FuenteEscenarios linea "valor" v)
      else Right (FactorCosto ob v)
  "excluir_insumo" -> do
    _ <- verificarInsumo obj
    Right (ExcluirInsumo (IdInsumo obj))
  "tope_inclusion" -> do
    _ <- verificarInsumo obj
    v <- leerDouble FuenteEscenarios linea "valor" rawVal
    if v < 0 || v > 100
      then Left (ValorFueraDeRango FuenteEscenarios linea "valor" v)
      else case mkFraccion (v / 100.0) of
             Just f  -> Right (TopeInclusion (IdInsumo obj) f)
             Nothing -> Left (ValorFueraDeRango FuenteEscenarios linea "valor" v)
  "factor_presupuesto" -> do
    ob <- parsearObjetivoLote obj
    v  <- leerDouble FuenteEscenarios linea "valor" rawVal
    if v <= 0
      then Left (ValorFueraDeRango FuenteEscenarios linea "valor" v)
      else Right (FactorPresupuesto ob v)
  "factor_requerimiento" -> do
    nut <- parsearCodigoNutriente obj
    v   <- leerDouble FuenteEscenarios linea "valor" rawVal
    if v <= 0
      then Left (ValorFueraDeRango FuenteEscenarios linea "valor" v)
      else Right (FactorRequerimiento nut v)
  otro -> Left (EnumeracionDesconocida FuenteEscenarios linea "tipo_ajuste" otro)
  where
    verificarInsumo i =
      if Map.member (IdInsumo i) catalogo
        then Right ()
        else Left (ReferenciaInexistente FuenteEscenarios linea i)
    parsearObjetivoInsumo "*" = Right Todos
    parsearObjetivoInsumo i   = verificarInsumo i >> Right (Solo i)
    parsearObjetivoLote "*"   = Right Todos
    parsearObjetivoLote l
      | Set.member (IdLote l) loteIds = Right (Solo l)
      | otherwise = Left (ReferenciaInexistente FuenteEscenarios linea l)
    parsearCodigoNutriente "PC"  = Right Proteina
    parsearCodigoNutriente "EM"  = Right Energia
    parsearCodigoNutriente "FIB" = Right Fibra
    parsearCodigoNutriente "CA"  = Right Calcio
    parsearCodigoNutriente "P"   = Right Fosforo
    parsearCodigoNutriente otro  = Left (EnumeracionDesconocida FuenteEscenarios linea "objetivo" otro)

detectarOrdenDuplicado :: [FilaEscenarioRaw] -> [ErrorParseo]
detectarOrdenDuplicado = fst . foldl step ([], Set.empty)
  where
    step (errs, vistos) r =
      let clave = (ferId r, ferOrden r)
          IdEscenario eid = ferId r
      in if Set.member clave vistos
           then (errs ++ [IdDuplicado FuenteEscenarios (ferLinea r) eid], vistos)
           else (errs, Set.insert clave vistos)

agruparEscenarios :: [FilaEscenarioRaw] -> [Escenario]
agruparEscenarios registros =
  let porId = Map.fromListWith (++) [(ferId r, [r]) | r <- registros]
  in [ Escenario eid (T.pack "Escenario " <> let IdEscenario t = eid in t)
         (map ferAjuste (sortOn ferOrden rs))
     | (eid, rs) <- Map.toAscList porId
     ]

-- ============================================================================
-- Frontera IO (aislada en este modulo)
-- ============================================================================

leerFuente :: FuenteCsv -> FilePath -> IO (Either ErrorParseo Text)
leerFuente fuente ruta = do
  res <- try (withFile ruta ReadMode (\h -> hSetEncoding h utf8 >> TIO.hGetContents h))
  case res of
    Left ex   -> pure (Left (ArchivoNoLegible fuente (T.pack (show (ex :: IOException)))))
    Right txt -> pure (Right txt)

cargarEntrada :: FilePath -> IO (Either [ErrorParseo] Entrada)
cargarEntrada dir = do
  eIns <- leerFuente FuenteInsumos (dir ++ "/insumos.csv")
  eLot <- leerFuente FuenteLotes (dir ++ "/lotes.csv")
  eEsc <- leerFuente FuenteEscenarios (dir ++ "/escenarios.csv")
  case (eIns, eLot, eEsc) of
    (Right tIns, Right tLot, Right tEsc) ->
      case (parsearInsumos tIns, parsearLotes tLot) of
        (Right cat, Right lots) ->
          case parsearEscenarios cat lots tEsc of
            Right escs -> pure (Right (Entrada cat lots escs))
            Left errs  -> pure (Left errs)
        (Left e1, Left e2) -> pure (Left (e1 ++ e2))
        (Left e1, _)       -> pure (Left e1)
        (_, Left e2)       -> pure (Left e2)
    _ ->
      let errs = [e | Left e <- [eIns, eLot, eEsc]]
      in pure (Left errs)
