# Beni pobreza

Script en R para estimar y visualizar PIB per capita (USD 2017) del departamento del Beni (Bolivia), usando:
- grilla de 0.25 grados
- agregacion municipal ponderada por area

## Archivo principal

- `Beni.r`

## Requisitos

- R (recomendado 4.x)
- Paquetes: `sf`, `readr`, `dplyr`, `terra`, `exactextractr`, `ggplot2`, `scales`

El script intenta instalar automaticamente los paquetes faltantes.

## Configuracion

Antes de ejecutar, revisa y ajusta en `Beni.r`:
- `dir_bol`
- `shp_bol`
- `csv_path`
- `year_target` (por defecto 2021)

## Ejecucion

Desde una consola R:

```r
source("Beni.r")
```

## Salidas esperadas

Se generan en la carpeta `Resultados_BENI/`:
- `mapa_grid_PIBpc_USD2017_BENI.png`
- `mapa_muni_PIBpc_USD2017_BENI.png`

## Nota

Si cambian los nombres de columnas del shapefile (por ejemplo `DEPARTAMEN`), actualiza el filtro correspondiente en el script.
