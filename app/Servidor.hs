{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Exception (SomeException, try)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

import Motor (Solicitud (..), ejecutarReporte)
import Optimizador (ConfigOptimizador (..))
import Serializacion ()

-- | Servidor HTTP minimo (sin framework): sirve el frontend en @/@ y expone
--   @POST /simular@ con cuerpo JSON de 'Solicitud' y respuesta JSON de
--   @[ReporteLote]@.
main :: IO ()
main = do
  mpuerto <- lookupEnv "PORT"
  let puerto = fromMaybe 8080 (mpuerto >>= (readMaybe :: String -> Maybe Int))
  sock <- socket AF_INET Stream 0
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet (fromIntegral puerto) 0)
  listen sock 10
  putStrLn ("Servidor en http://localhost:" ++ show puerto
             ++ "  (GET / , POST /simular)")
  loop sock

loop :: Socket -> IO ()
loop sock = do
  (conn, _) <- accept sock
  _ <- try (atender conn) :: IO (Either SomeException ())
  close conn
  loop sock

-- | Limite de nodos obligatorio del lado servidor: nunca se ejecuta una
--   solicitud sin cota y se acota incluso si el cliente pide una enorme.
limiteNodosDefecto :: Int
limiteNodosDefecto = 200000

limiteNodosMax :: Int
limiteNodosMax = 2000000

configServidor :: ConfigOptimizador -> ConfigOptimizador
configServidor cfg =
  cfg { cfgMaxNodos = Just (max 1 (min limiteNodosMax pedido)) }
  where
    pedido = fromMaybe limiteNodosDefecto (cfgMaxNodos cfg)

atender :: Socket -> IO ()
atender conn = do
  peticion <- recibirPeticion conn BS.empty
  case peticion of
    Nothing -> pure ()
    Just (metodo, ruta, cuerpo)
      | metodo == "OPTIONS" ->
          responder conn 204 "text/plain; charset=utf-8" BS.empty
      | metodo == "GET" && ruta `elem` ["/", "/index.html"] ->
          servirArchivo conn "gui/index.html" "text/html; charset=utf-8"
      | metodo == "POST" && ruta == "/simular" ->
          case A.eitherDecodeStrict' cuerpo of
            Left err ->
              responderJSON conn 400 (A.encode (A.object ["error" A..= err]))
            Right sol ->
              let seguro = sol { solConfig = configServidor (solConfig (sol :: Solicitud)) }
              in responderJSON conn 200 (A.encode (ejecutarReporte seguro))
      | otherwise ->
          responderJSON conn 404
            (A.encode (A.object ["error" A..= ("ruta no encontrada" :: String)]))

servirArchivo :: Socket -> FilePath -> BS.ByteString -> IO ()
servirArchivo conn ruta tipo = do
  contenido <- try (BS.readFile ruta) :: IO (Either SomeException BS.ByteString)
  case contenido of
    Right bytes -> responder conn 200 tipo bytes
    Left _ ->
      responderJSON conn 404
        (A.encode (A.object ["error" A..= ("no se encontro " ++ ruta)]))

-- | Acumula bytes hasta completar cabeceras y cuerpo segun Content-Length.
recibirPeticion :: Socket -> BS.ByteString -> IO (Maybe (String, String, BS.ByteString))
recibirPeticion conn buf =
  case BS.breakSubstring "\r\n\r\n" buf of
    (cabeceras, resto)
      | BS.null resto -> do
          trozo <- recv conn 4096
          if BS.null trozo
            then pure Nothing
            else recibirPeticion conn (buf <> trozo)
      | otherwise -> do
          let cuerpoInicial = BS.drop 4 resto
              longitud      = contentLength cabeceras
          cuerpo <- completarCuerpo conn longitud cuerpoInicial
          pure (parsearLinea cabeceras cuerpo)

completarCuerpo :: Socket -> Int -> BS.ByteString -> IO BS.ByteString
completarCuerpo conn longitud inicial
  | BS.length inicial >= longitud = pure (BS.take longitud inicial)
  | otherwise = do
      trozo <- recv conn (longitud - BS.length inicial)
      if BS.null trozo
        then pure inicial
        else completarCuerpo conn longitud (inicial <> trozo)

contentLength :: BS.ByteString -> Int
contentLength cabeceras =
  case [v | l <- BC.lines (BC.map toLowerAscii cabeceras)
          , "content-length:" `BC.isPrefixOf` l
          , let v = BC.strip (BC.drop (BC.length "content-length:") l)] of
    (v : _) -> fromMaybe 0 (readMaybe (BC.unpack v))
    []      -> 0

toLowerAscii :: Char -> Char
toLowerAscii c
  | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
  | otherwise            = c

parsearLinea :: BS.ByteString -> BS.ByteString -> Maybe (String, String, BS.ByteString)
parsearLinea cabeceras cuerpo =
  case BC.lines cabeceras of
    (linea : _) ->
      case BC.words linea of
        (m : p : _) -> Just (BC.unpack m, BC.unpack p, cuerpo)
        _           -> Nothing
    [] -> Nothing

responderJSON :: Socket -> Int -> BL.ByteString -> IO ()
responderJSON conn codigo cuerpoLazy =
  responder conn codigo "application/json; charset=utf-8" (BL.toStrict cuerpoLazy)

responder :: Socket -> Int -> BS.ByteString -> BS.ByteString -> IO ()
responder conn codigo tipo cuerpo = do
  let cabecera = BC.pack $
        "HTTP/1.1 " ++ show codigo ++ " " ++ razon codigo ++ "\r\n"
          ++ "Content-Type: " ++ BC.unpack tipo ++ "\r\n"
          ++ "Content-Length: " ++ show (BS.length cuerpo) ++ "\r\n"
          ++ "Access-Control-Allow-Origin: *\r\n"
          ++ "Access-Control-Allow-Methods: GET, POST, OPTIONS\r\n"
          ++ "Access-Control-Allow-Headers: Content-Type\r\n"
          ++ "Connection: close\r\n\r\n"
  sendAll conn (cabecera <> cuerpo)

razon :: Int -> String
razon c = case c of
  200 -> "OK"
  204 -> "No Content"
  400 -> "Bad Request"
  404 -> "Not Found"
  _   -> "Error"
