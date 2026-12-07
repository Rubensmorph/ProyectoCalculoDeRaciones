# Motor Funcional Puro de Raciones y Costos Agropecuarios

Motor en Haskell que, dado un catálogo de insumos, los requerimientos de un lote
y un conjunto de escenarios, calcula la **ración de mínimo costo** o explica de
forma estructurada por qué no existe. Núcleo 100 % puro; el IO queda aislado en
`Parser.hs` y en los ejecutables.

## Requisitos

- GHC 9.6 y Cabal
- Dependencias: `base`, `containers`, `text`, `aeson`, `bytestring`, `network`, `QuickCheck`

## Uso

### CLI

```bash
cabal run motor-raciones -- data 5
```

Argumentos: `[directorio_de_csv] [paso_porcentual]` (por defecto `data` y `5`).

### Servidor + GUI

```bash
cabal run servidor-raciones          # http://localhost:8080
# o con otro puerto
PORT=9000 cabal run servidor-raciones
```

Abre `http://localhost:8080/` en el navegador. El servidor sirve
`gui/index.html` y expone:

| Método | Ruta        | Descripción                                   |
| ------ | ----------- | --------------------------------------------- |
| `GET`  | `/`         | Frontend web                                   |
| `POST` | `/simular`  | `Solicitud` JSON → `[ReporteLote]` JSON        |

El servidor impone una cota de búsqueda (`cfgMaxNodos`): si se omite usa
200 000 nodos y nunca acepta más de 2 000 000.

Ejemplo de solicitud: ver `gui/index.html` (presets) o ejecutar

```bash
curl -X POST http://localhost:8080/simular \
  -H 'Content-Type: application/json' \
  --data-binary @solicitud.json
```

### Pruebas

```bash
cabal build
cabal test
```

La suite cubre parser, validación, optimizador con poda (contrastado con fuerza
bruta vía QuickCheck), escenarios, reportes y serialización JSON.

## Arquitectura

```
app/Main.hs          CLI
app/Servidor.hs      API HTTP JSON
gui/index.html       frontend
src/Tipos.hs         vocabulario del dominio
src/Parser.hs        parseo CSV (única frontera IO del núcleo)
src/Validacion.hs    reglas y evaluación de mezclas
src/Optimizador.hs   búsqueda recursiva con poda
src/Escenarios.hs    ajustes como funciones de orden superior
src/Reporte.hs       renderizado puro a Text
src/Motor.hs         fachada pura (ejecutar / ejecutarReporte / validarEntrada)
src/ReporteDatos.hs  reporte estructurado para la GUI
src/Serializacion.hs instancias ToJSON / FromJSON
```

Reglas del proyecto: sin `error`, `head` ni `fromJust`; errores como `Either`
con constructores de dominio; aritmética de mezclas en pasos enteros; cero
warnings con `-Wall -Wincomplete-patterns`.
