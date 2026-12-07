module Main where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import Text.Read (readMaybe)

import Escenarios (simularLotes)
import Optimizador (ConfigOptimizador (..))
import Parser (cargarEntrada)
import Reporte (renderComparativa, renderErroresParseo)

-- | Configuracion a partir de argumentos: [directorio] [paso_pct].
argsAConfig :: [String] -> (FilePath, ConfigOptimizador)
argsAConfig args =
  let dir  = case args of
               (d : _) -> d
               []      -> "data"
      paso = case drop 1 args of
               (s : _) -> case readMaybe s :: Maybe Int of
                            Just n | n > 0 && 100 `mod` n == 0 -> n
                            _                                  -> 5
               []      -> 5
  in (dir, ConfigOptimizador paso Nothing)

main :: IO ()
main = do
  args <- getArgs
  let (dir, cfg) = argsAConfig args
  resultado <- cargarEntrada dir
  case resultado of
    Left errs -> TIO.putStr (renderErroresParseo errs)
    Right ent ->
      TIO.putStr $ T.unlines
        [ renderComparativa cmp | cmp <- simularLotes cfg ent ]
