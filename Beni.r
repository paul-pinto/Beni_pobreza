# =========================================================
# Bolivia — PIB per cápita (USD 2017) | DEPARTAMENTO DEL BENI
# Grilla 0.25° + Municipios (ponderado por área) - SOLO BENI
# Salidas:
#  - mapa_grid_PIBpc_USD2017_BENI.png     (grilla 0.25°)
#  - mapa_muni_PIBpc_USD2017_BENI.png     (municipios ponderados por superficie)
# =========================================================

# Paquetes
req <- c("sf","readr","dplyr","terra","exactextractr","ggplot2","scales")
to_install <- setdiff(req, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install, dependencies = TRUE)
invisible(lapply(req, library, character.only = TRUE))

# ----------------- Rutas / parámetros (AJUSTAR) -----------------
dir_bol  <- "I:/ECONOMÍA Y FINANZAS/TÓPICO AVANZADOS DE ECONOMETRÍA_MÉTODOS BAYESIANOS_CIENCIA DE DATOS Y ECONOMETRÍA ESPACIAL - GEM/2. Econometría Espacial/Sesión 03/Bolivia_municipios"
shp_bol  <- file.path(dir_bol, "Division_Municipal_2018.shp")
csv_path <- "D:/DESCARGAS/INE/0_25deg/final_GDP_0_25deg_postadjust_pop_dens_0_adjust.csv"

year_target <- 2021
iso_target  <- "BOL"
grid_res    <- 0.25

out_dir <- "Resultados_BENI"; if (!dir.exists(out_dir)) dir.create(out_dir, TRUE)
out_grid_png <- file.path(out_dir, "mapa_grid_PIBpc_USD2017_BENI.png")
out_muni_png <- file.path(out_dir, "mapa_muni_PIBpc_USD2017_BENI.png")

# Mostrar en pantalla y guardar archivo al mismo tiempo
show_plot <- function(p) {
  if (.Platform$OS.type == "windows" && interactive()) {
    windows()
    print(p)
  } else {
    print(p)
  }
}

open_outputs <- function(paths_png) {
  if (.Platform$OS.type != "windows") return(invisible(NULL))
  existing <- paths_png[file.exists(paths_png)]
  if (!length(existing)) return(invisible(NULL))
  for (p in existing) {
    try(shell.exec(normalizePath(p, winslash = "\\")), silent = TRUE)
    Sys.sleep(0.4)
  }
}

# Paleta continua (paper-like: amarillo -> azul oscuro) y rango visual
pal_cont <- c("#FFF176","#FFCA62","#FF9E63","#F06B55","#D94858",
              "#A43B7B","#6F3BA2","#4A40AC","#2B3D9A","#182C6E")
lim_vis  <- c(2000, 6000)  # para barra continua; valores fuera se "aplastan" a los extremos

# ----------------- 1) Shapefile - FILTRAR SOLO BENI -----------------
bol_sf <- sf::st_read(shp_bol, quiet = TRUE) |> sf::st_make_valid()
if (is.na(sf::st_crs(bol_sf))) sf::st_crs(bol_sf) <- sf::st_crs(4326)

# FILTRO: Solo municipios del BENI
print("Columnas disponibles en el shapefile:")
print(names(bol_sf))

# La columna se llama "DEPARTAMEN" y contiene "Beni"
beni_sf <- bol_sf[bol_sf$DEPARTAMEN == "Beni" & !is.na(bol_sf$DEPARTAMEN), ]

# Verificar que tenemos los 18 municipios del Beni
cat(sprintf("Municipios del Beni encontrados: %d\n", nrow(beni_sf)))
if (nrow(beni_sf) == 0) {
  cat("¡ERROR! No se encontraron municipios del Beni. Verifica el nombre de la columna departamental.\n")
  cat("Valores únicos en columnas candidatas:\n")
  for (col in names(bol_sf)) {
    if (grepl("dep|depart", tolower(col))) {
      cat(sprintf("Columna '%s': %s\n", col, paste(unique(bol_sf[[col]]), collapse=", ")))
    }
  }
  stop("Revisa el filtro del departamento")
}

# Asegurar que todo esté en WGS84 y obtener bbox del Beni
beni_sf <- sf::st_transform(beni_sf, crs = 4326)  # Forzar a WGS84

bbox_beni <- as.numeric(sf::st_bbox(beni_sf))
names(bbox_beni) <- c("xmin", "ymin", "xmax", "ymax")

cat(sprintf("Bbox Beni original: %.4f, %.4f, %.4f, %.4f\n", 
            bbox_beni["xmin"], bbox_beni["ymin"], bbox_beni["xmax"], bbox_beni["ymax"]))

# Verificar que las coordenadas sean razonables para Bolivia
if (bbox_beni["xmin"] < -80 && bbox_beni["xmax"] > -50 && 
    bbox_beni["ymin"] < -5 && bbox_beni["ymax"] > -25) {
  cat("✓ Bbox parece correcto para Bolivia\n")
  # Expandir un poco el bbox para asegurar cobertura completa
  buffer <- 0.2
  bbox_beni["xmin"] <- bbox_beni["xmin"] - buffer
  bbox_beni["ymin"] <- bbox_beni["ymin"] - buffer  
  bbox_beni["xmax"] <- bbox_beni["xmax"] + buffer
  bbox_beni["ymax"] <- bbox_beni["ymax"] + buffer
} else {
  cat("⚠ Bbox parece incorrecto, usando bbox manual para el Beni\n")
  # Bbox manual aproximado del departamento del Beni
  bbox_beni <- c(xmin = -67.5, ymin = -15.5, xmax = -63.0, ymax = -10.0)
}

cat(sprintf("Bbox Beni final: %.4f, %.4f, %.4f, %.4f\n", 
            bbox_beni["xmin"], bbox_beni["ymin"], bbox_beni["xmax"], bbox_beni["ymax"]))

beni_outline <- sf::st_union(beni_sf)  # borde para overlay en el mapa de grilla

# ----------------- 2) CSV por chunks -> GDPC por celda (SOLO ÁREA BENI) -----------------
cols_found <- NULL; collector <- list()
detect_cols <- function(nm){
  nm_lower <- tolower(nm)
  list(
    iso   = nm[nm_lower %in% c("iso","country_iso")][1],
    year  = nm[nm_lower %in% c("year")][1], 
    lon   = nm[nm_lower %in% c("lon","longitude","lng","x")][1],
    lat   = nm[nm_lower %in% c("lat","latitude","y")][1],
    gcp   = nm[nm_lower %in% c("predicted_gcp_const_2017_usd")][1],  # billions USD2017
    pop   = nm[nm_lower %in% c("pop_cell","population","pop")][1],
    gdpcI = nm[nm_lower %in% c("cell_gdpc_const_2017_usd")][1]       # fallback
  )
}

cb <- readr::SideEffectChunkCallback$new(function(df, pos){
  # Debugging en primer chunk
  if (is.null(cols_found)) {
    cat(sprintf("Procesando chunk %d, filas: %d\n", pos, nrow(df)))
    names(df) <- tolower(names(df))
    cols_found <<- detect_cols(names(df))
    cf <- cols_found
    cat("Columnas detectadas:\n")
    cat(sprintf("  iso: %s\n", ifelse(is.na(cf$iso), "NO ENCONTRADO", cf$iso)))
    cat(sprintf("  year: %s\n", ifelse(is.na(cf$year), "NO ENCONTRADO", cf$year)))
    cat(sprintf("  lon: %s\n", ifelse(is.na(cf$lon), "NO ENCONTRADO", cf$lon)))
    cat(sprintf("  lat: %s\n", ifelse(is.na(cf$lat), "NO ENCONTRADO", cf$lat)))
    cat(sprintf("  gcp: %s\n", ifelse(is.na(cf$gcp), "NO ENCONTRADO", cf$gcp)))
    cat(sprintf("  pop: %s\n", ifelse(is.na(cf$pop), "NO ENCONTRADO", cf$pop)))
    cat(sprintf("  gdpcI: %s\n", ifelse(is.na(cf$gdpcI), "NO ENCONTRADO", cf$gdpcI)))
    
    # Verificar datos de Bolivia en este chunk
    if (!is.na(cf$iso) && cf$iso %in% names(df)) {
      bol_rows <- df[df[[cf$iso]] == "bol", ]
      cat(sprintf("Filas de Bolivia en este chunk: %d\n", nrow(bol_rows)))
      if (nrow(bol_rows) > 0) {
        cat(sprintf("Años únicos Bolivia: %s\n", paste(unique(bol_rows[[cf$year]]), collapse=", ")))
        cat(sprintf("Bbox datos Bolivia: lon %.2f-%.2f, lat %.2f-%.2f\n", 
                    min(bol_rows[[cf$lon]], na.rm=T), max(bol_rows[[cf$lon]], na.rm=T),
                    min(bol_rows[[cf$lat]], na.rm=T), max(bol_rows[[cf$lat]], na.rm=T)))
      }
    }
  } else {
    names(df) <- tolower(names(df))
  }
  
  cf <- cols_found
  
  # Filtrar por ISO, año y bbox del Beni
  d <- df[
    (df[[cf$iso]] == "bol") &
      (df[[cf$year]] == year_target) &
      (df[[cf$lon]] >= bbox_beni["xmin"] & df[[cf$lon]] <= bbox_beni["xmax"]) &
      (df[[cf$lat]] >= bbox_beni["ymin"] & df[[cf$lat]] <= bbox_beni["ymax"]),
    , drop = FALSE
  ]
  
  if (pos == 1 && nrow(d) == 0) {
    cat("No se encontraron filas después del filtro en el primer chunk!\n")
    cat(sprintf("Filtros aplicados: iso='bol', year=%d, bbox=(%.2f,%.2f,%.2f,%.2f)\n", 
                year_target, bbox_beni["xmin"], bbox_beni["ymin"], bbox_beni["xmax"], bbox_beni["ymax"]))
  }
  
  if (!nrow(d)) return(invisible(NULL))
  
  have_gcp <- !is.na(cf$gcp) && cf$gcp %in% names(d)
  have_pop <- !is.na(cf$pop) && cf$pop %in% names(d)
  
  if (have_gcp && have_pop) {
    d <- d[, c(cf$lon, cf$lat, cf$gcp, cf$pop), drop = FALSE]
    names(d) <- c("lon","lat","gcp_bil","pop")
    d$gcp_bil <- suppressWarnings(as.numeric(d$gcp_bil))
    d$pop     <- suppressWarnings(as.numeric(d$pop))
    d <- d[is.finite(d$gcp_bil) & is.finite(d$pop) & d$pop > 0, , drop=FALSE]
    if (!nrow(d)) return(invisible(NULL))
    d$gdpc <- (d$gcp_bil * 1e9) / d$pop  # USD 2017 per cápita
    d <- d[, c("lon","lat","gdpc")]
  } else {
    # fallback: columna I
    if (is.na(cf$gdpcI) || !cf$gdpcI %in% names(d)) {
      cat("ERROR: No se puede usar fallback, columna GDPC no encontrada\n")
      return(invisible(NULL))
    }
    d <- d[, c(cf$lon, cf$lat, cf$gdpcI), drop = FALSE]
    names(d) <- c("lon","lat","gdpc")
    d$gdpc <- suppressWarnings(as.numeric(d$gdpc))
    d <- d[is.finite(d$gdpc), , drop=FALSE]
    # si parece estar en miles, reescala
    if (nrow(d) && is.finite(stats::quantile(d$gdpc, 0.95, na.rm=TRUE)) &&
        stats::quantile(d$gdpc, 0.95, na.rm=TRUE) < 100) d$gdpc <- d$gdpc * 1e3
  }
  
  if (nrow(d) > 0) cat(sprintf("Chunk %d: %d celdas agregadas\n", pos, nrow(d)))
  collector[[length(collector)+1]] <<- d
})

cat("Leyendo datos CSV para el área del Beni...\n")

# Debugging: revisar una muestra del CSV primero
cat("Revisando estructura del CSV...\n")
sample_df <- readr::read_csv(csv_path, n_max = 1000, show_col_types = FALSE)
cat("Columnas encontradas:\n")
print(names(sample_df))
cat("Primeras filas de Bolivia:\n")
sample_bolivia <- sample_df[sample_df$iso == "BOL", ]
if(nrow(sample_bolivia) > 0) {
  print(head(sample_bolivia[, c("iso", "year", "longitude", "latitude", "predicted_GCP_const_2017_USD", "pop_cell")]))
  cat(sprintf("Filas de Bolivia encontradas: %d\n", nrow(sample_bolivia)))
  cat(sprintf("Rango longitudes Bolivia: %.2f a %.2f\n", min(sample_bolivia$longitude, na.rm=T), max(sample_bolivia$longitude, na.rm=T)))
  cat(sprintf("Rango latitudes Bolivia: %.2f a %.2f\n", min(sample_bolivia$latitude, na.rm=T), max(sample_bolivia$latitude, na.rm=T)))
} else {
  cat("No se encontró Bolivia en la muestra. Valores únicos de ISO:\n")
  print(unique(sample_df$iso))
}

readr::read_csv_chunked(file = csv_path, callback = cb, chunk_size = 1e6,
                        progress = TRUE, show_col_types = FALSE)
cells <- dplyr::bind_rows(collector)
cat(sprintf("Celdas encontradas en el Beni: %d\n", nrow(cells)))

# Si no encontramos celdas, intentemos con un bbox más amplio
if(nrow(cells) == 0) {
  cat("\n¡No se encontraron celdas! Intentando con bbox más amplio...\n")
  
  # Expandir bbox significativamente
  bbox_amplio <- bbox_beni
  buffer_amplio <- 1.0  # 1 grado de buffer
  bbox_amplio["xmin"] <- bbox_amplio["xmin"] - buffer_amplio
  bbox_amplio["ymin"] <- bbox_amplio["ymin"] - buffer_amplio  
  bbox_amplio["xmax"] <- bbox_amplio["xmax"] + buffer_amplio
  bbox_amplio["ymax"] <- bbox_amplio["ymax"] + buffer_amplio
  
  cat(sprintf("Bbox ampliado: %.2f, %.2f, %.2f, %.2f\n", 
              bbox_amplio["xmin"], bbox_amplio["ymin"], bbox_amplio["xmax"], bbox_amplio["ymax"]))
  
  # Reiniciar collector y probar con bbox ampliado
  collector <- list()
  
  cb_amplio <- readr::SideEffectChunkCallback$new(function(df, pos){
    names(df) <- tolower(names(df))
    cf <- cols_found
    
    # Filtrar con bbox ampliado
    d <- df[
      (df[[cf$iso]] %in% c(tolower(iso_target), iso_target)) &
        (df[[cf$year]] == year_target) &
        (df[[cf$lon]] >= bbox_amplio["xmin"] & df[[cf$lon]] <= bbox_amplio["xmax"]) &
        (df[[cf$lat]] >= bbox_amplio["ymin"] & df[[cf$lat]] <= bbox_amplio["ymax"]),
      , drop = FALSE
    ]
    if (!nrow(d)) return(invisible(NULL))
    
    have_gcp <- !is.na(cf$gcp) && cf$gcp %in% names(d)
    have_pop <- !is.na(cf$pop) && cf$pop %in% names(d)
    
    if (have_gcp && have_pop) {
      d <- d[, c(cf$lon, cf$lat, cf$gcp, cf$pop), drop = FALSE]
      names(d) <- c("lon","lat","gcp_bil","pop")
      d$gcp_bil <- suppressWarnings(as.numeric(d$gcp_bil))
      d$pop     <- suppressWarnings(as.numeric(d$pop))
      d <- d[is.finite(d$gcp_bil) & is.finite(d$pop) & d$pop > 0, , drop=FALSE]
      if (!nrow(d)) return(invisible(NULL))
      d$gdpc <- (d$gcp_bil * 1e9) / d$pop
      d <- d[, c("lon","lat","gdpc")]
    } else {
      stopifnot(!is.na(cf$gdpcI), cf$gdpcI %in% names(d))
      d <- d[, c(cf$lon, cf$lat, cf$gdpcI), drop = FALSE]
      names(d) <- c("lon","lat","gdpc")
      d$gdpc <- suppressWarnings(as.numeric(d$gdpc))
      d <- d[is.finite(d$gdpc), , drop=FALSE]
      if (nrow(d) && is.finite(stats::quantile(d$gdpc, 0.95, na.rm=TRUE)) &&
          stats::quantile(d$gdpc, 0.95, na.rm=TRUE) < 100) d$gdpc <- d$gdpc * 1e3
    }
    collector[[length(collector)+1]] <<- d
  })
  
  cat("Reintentando con bbox ampliado...\n")
  readr::read_csv_chunked(file = csv_path, callback = cb_amplio, chunk_size = 1e6,
                          progress = TRUE, show_col_types = FALSE)
  cells <- dplyr::bind_rows(collector)
  cat(sprintf("Celdas encontradas con bbox ampliado: %d\n", nrow(cells)))
  
  # Si encontramos celdas con bbox ampliado, filtrar solo las que están dentro del Beni
  if(nrow(cells) > 0) {
    cat("Filtrando celdas que intersectan con municipios del Beni...\n")
    cells_sf <- sf::st_as_sf(cells, coords = c("lon", "lat"), crs = 4326)
    intersect_beni <- sf::st_intersects(cells_sf, beni_outline, sparse = FALSE)[,1]
    cells <- cells[intersect_beni, ]
    cat(sprintf("Celdas finales dentro del Beni: %d\n", nrow(cells)))
  }
}

stopifnot(nrow(cells) > 0)

# ----------------- 3) MAPA EN GRILLA 0.25° (SOLO BENI) -----------------
p_grid <- ggplot() +
  geom_tile(
    data = cells,
    aes(x = lon, y = lat, fill = pmin(pmax(gdpc, lim_vis[1]), lim_vis[2])),
    width = grid_res, height = grid_res
  ) +
  geom_sf(data = beni_outline, fill = NA, color = "grey30", size = 0.4) +
  scale_fill_gradientn(
    colours = pal_cont, limits = lim_vis, oob = scales::squish,
    name = "PIB per cápita (USD)"
  ) +
  coord_sf(xlim = bbox_beni[c("xmin","xmax")], ylim = bbox_beni[c("ymin","ymax")], expand = FALSE) +
  labs(
    title = "PIB per cápita 2021 por celdas (0.25° × 0.25°) - Departamento del Beni",
    subtitle = "Precios constantes (USD 2017)",
    caption = "Fuente: Rossi-Hansberg & Zhang (2025) · Elaboración propia"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text=element_blank(), axis.title=element_blank(), panel.grid=element_blank())

show_plot(p_grid)
ggsave(out_grid_png, p_grid, width = 12, height = 9, dpi = 300)

# ----------------- 4) MAPA MUNICIPAL BENI (ponderado por superficie) -----------------
cat("\n=== GENERANDO MAPA MUNICIPAL SUAVIZADO ===\n")

# Rasterizo la grilla y hago promedio área-ponderado por municipio
r <- terra::rast(xmin=bbox_beni["xmin"], xmax=bbox_beni["xmax"],
                 ymin=bbox_beni["ymin"], ymax=bbox_beni["ymax"],
                 resolution=grid_res, crs="EPSG:4326")

cat("Creando raster para interpolación...\n")
cell_id <- terra::cellFromXY(r, as.matrix(cells[,c("lon","lat")]))

# Verificar y limpiar NAs
cat(sprintf("Celdas totales: %d, NAs: %d\n", length(cell_id), sum(is.na(cell_id))))

# Filtrar solo celdas válidas (sin NAs)
valid_indices <- !is.na(cell_id)
if (sum(valid_indices) == 0) {
  stop("No hay celdas válidas dentro del raster del Beni")
}

cell_data <- data.frame(
  cell = cell_id[valid_indices], 
  gdpc = cells$gdpc[valid_indices]
)

by_cell <- dplyr::summarise(
  dplyr::group_by(cell_data, cell),
  gdpc = mean(gdpc, na.rm = TRUE)
)

# Asignar valores al raster solo para celdas válidas
r[by_cell$cell] <- by_cell$gdpc
cat(sprintf("Raster creado con %d celdas con datos\n", nrow(by_cell)))

cat("Calculando PIB per cápita promedio ponderado por área para cada municipio...\n")
w <- terra::cellSize(r, unit="m")  # pesos por área de celda
gdpc_muni <- exactextractr::exact_extract(
  x = r, y = beni_sf, fun = "weighted_mean", weights = w, progress = TRUE
)

beni_sf$GDPC_USD2017 <- as.numeric(gdpc_muni)
beni_sf$GDPC_USD2017[!is.finite(beni_sf$GDPC_USD2017)] <- NA_real_

# Verificar resultados
municipios_con_datos <- sum(!is.na(beni_sf$GDPC_USD2017))
cat(sprintf("Municipios con datos PIB: %d de %d\n", municipios_con_datos, nrow(beni_sf)))

if (municipios_con_datos > 0) {
  cat(sprintf("Rango PIB municipal: %.0f - %.0f USD\n", 
              min(beni_sf$GDPC_USD2017, na.rm=T), max(beni_sf$GDPC_USD2017, na.rm=T)))
  
  # Ajustar límites visuales si es necesario
  rango_real <- range(beni_sf$GDPC_USD2017, na.rm = TRUE)
  if (rango_real[2] < lim_vis[1] || rango_real[1] > lim_vis[2]) {
    lim_vis_muni <- c(floor(rango_real[1]/100)*100, ceiling(rango_real[2]/100)*100)
    cat(sprintf("Ajustando límites visuales a: %.0f - %.0f\n", lim_vis_muni[1], lim_vis_muni[2]))
  } else {
    lim_vis_muni <- lim_vis
  }
  
  p_muni <- ggplot(beni_sf) +
    geom_sf(aes(fill = pmin(pmax(GDPC_USD2017, lim_vis_muni[1]), lim_vis_muni[2])),
            color = "white", size = 0.3) +
    scale_fill_gradientn(
      colours = pal_cont,
      limits  = lim_vis_muni,
      oob     = scales::squish,
      name    = "PIB per cápita (USD)",
      guide   = guide_colourbar(
        barwidth  = 20,   
        barheight = 0.8,  
        title.position = "top",
        title.hjust    = 0.5,
        label.hjust    = 0.5
      )
    ) +
    labs(
      title = "PIB per cápita 2021 - Municipios del Departamento del Beni",
      subtitle = "Precios constantes en USD (promedio área-ponderado desde grilla 0.25°)",
      caption = "Fuente: Elaboración propia en base a Rossi-Hansberg & Zhang (2025)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      axis.text = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank(),
      legend.position = "bottom",
      legend.box.margin = margin(t = 4, r = 12, b = 4, l = 12),
      legend.text  = element_text(margin = margin(t = 2, r = 8, b = 0, l = 8))
    )
  
  show_plot(p_muni)
  ggsave(out_muni_png, p_muni, width = 12, height = 9, dpi = 300)
  
  cat("✓ Mapa municipal guardado exitosamente\n")
} else {
  cat("❌ No se pudieron calcular datos municipales\n")
}

# ----------------- Chequeo rápido de rango y resumen -----------------
rng_grid <- range(cells$gdpc, na.rm = TRUE)
rng_muni <- range(beni_sf$GDPC_USD2017, na.rm = TRUE)
cat(sprintf("Rango celdas Beni:  %.1f – %.1f  |  Rango municipios Beni:  %.1f – %.1f\n",
            rng_grid[1], rng_grid[2], rng_muni[1], rng_muni[2]))

# Mostrar lista de municipios del Beni con su PIB per cápita
cat("\n=== RESUMEN POR MUNICIPIO DEL BENI ===\n")
# Asumiendo que hay una columna con nombre de municipio (ajustar según tu shapefile)
if ("MUNICIPIO" %in% names(beni_sf)) {
  municipio_col <- "MUNICIPIO"
} else if ("NOM_MUN" %in% names(beni_sf)) {
  municipio_col <- "NOM_MUN"  
} else if ("NOMBRE" %in% names(beni_sf)) {
  municipio_col <- "NOMBRE"
} else {
  municipio_col <- names(beni_sf)[1]  # usar primera columna como fallback
  cat("Nota: usando columna '", municipio_col, "' como nombre del municipio\n")
}

resumen <- beni_sf %>%
  sf::st_drop_geometry() %>%
  dplyr::select(all_of(municipio_col), GDPC_USD2017) %>%
  dplyr::arrange(desc(GDPC_USD2017))

print(resumen)

cat(sprintf("\nTotal municipios procesados: %d\n", nrow(beni_sf)))
cat(sprintf("PIB per cápita promedio del Beni: %.1f USD\n", mean(beni_sf$GDPC_USD2017, na.rm = TRUE)))
cat(sprintf("PIB per cápita mediano del Beni: %.1f USD\n", median(beni_sf$GDPC_USD2017, na.rm = TRUE)))

# Abrir salidas al final para asegurar que se lancen ambas
open_outputs(c(out_grid_png, out_muni_png))

