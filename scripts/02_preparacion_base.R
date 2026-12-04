
# =========================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =========================================================
# SCRIPT 02: PREPARACION Y VALIDACION DE LA BASE
# =========================================================

library(readxl)
library(dplyr)
library(janitor)
library(ggplot2)
library(scales)

# =========================================================
# 1. CONFIGURACION
# =========================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "datos/procesados",
  "resultados/auditoria",
  "resultados/tablas",
  "resultados/graficos",
  "documentacion"
)

for (carpeta in carpetas) {
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# =========================================================
# 2. IMPORTAR BASE ORIGINAL
# =========================================================

ruta <- "datos/BASE DE DATOS.xlsx"

stopifnot(file.exists(ruta))

datos <- read_excel(ruta, sheet = "Sheet1") |>
  clean_names()

n_original <- nrow(datos)

cat("\n===== BASE ORIGINAL =====\n")

cat("Observaciones:", n_original, "\n")
cat("Variables:", ncol(datos), "\n")

# =========================================================
# 3. VERIFICAR VARIABLES NECESARIAS
# =========================================================

requeridas <- c(
  "calidad_empleo",
  "provincia",
  "mujer",
  "edad",
  "urbano",
  "educacion",
  "fexp",
  "establecimientos",
  "alojamiento",
  "entradas_turismo"
)

faltantes <- setdiff(
  requeridas,
  names(datos)
)

if (length(faltantes) > 0) {
  stop(
    paste(
      "Faltan variables:",
      paste(faltantes, collapse = ", ")
    )
  )
}

# =========================================================
# 4. REVISAR ENTRADAS TURISTICAS DIRECTAMENTE DEL EXCEL
# =========================================================

cat("\n===== REVISION DE ENTRADAS TURISTICAS =====\n")

cabecera <- read_excel(
  ruta,
  sheet = "Sheet1",
  n_max = 0
)

nombres <- make_clean_names(
  names(cabecera)
)

tipos <- ifelse(
  nombres %in% c(
    "provincia",
    "entradas_turismo"
  ),
  "text",
  "skip"
)

entradas_originales <- read_excel(
  ruta,
  sheet = "Sheet1",
  col_types = tipos
) |>
  clean_names()

revision_entradas <- entradas_originales |>
  count(
    entradas_turismo,
    name = "frecuencia",
    sort = TRUE
  )

print(revision_entradas, n = 30)

write.csv(
  revision_entradas,
  "resultados/auditoria/revision_entradas.csv",
  row.names = FALSE
)

revision_entradas_prov <- entradas_originales |>
  group_by(provincia) |>
  summarise(
    observaciones = n(),
    faltantes = sum(is.na(entradas_turismo)),
    valores_distintos = n_distinct(
      entradas_turismo,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(revision_entradas_prov, n = Inf)

write.csv(
  revision_entradas_prov,
  "resultados/auditoria/entradas_por_provincia.csv",
  row.names = FALSE
)

# No se incorporan las entradas al indice turistico
# hasta verificar su naturaleza y fuente.

# =========================================================
# 5. VALIDAR CODIFICACION BINARIA
# =========================================================

cat("\n===== VALIDACION DE VARIABLES BINARIAS =====\n")

binarias <- c(
  "calidad_empleo",
  "mujer",
  "urbano"
)

for (v in binarias) {
  
  cat("\nVariable:", v, "\n")
  
  print(table(
    datos[[v]],
    useNA = "always"
  ))
  
  stopifnot(
    all(datos[[v]] %in% c(0, 1))
  )
  
}

# =========================================================
# 6. VALIDAR EDAD Y EDUCACION
# =========================================================

cat("\n===== EDAD Y EDUCACION =====\n")

print(summary(datos$edad))

print(table(datos$educacion))

stopifnot(
  all(is.finite(datos$edad)),
  all(datos$edad >= 15),
  all(datos$educacion %in% 1:5)
)

# No se asignan etiquetas educativas hasta consultar
# el diccionario oficial de la base de origen.

# =========================================================
# 7. VALIDAR FACTORES DE EXPANSION
# =========================================================

cat("\n===== FACTORES DE EXPANSION =====\n")

stopifnot(
  is.numeric(datos$fexp),
  all(is.finite(datos$fexp)),
  all(datos$fexp > 0)
)

print(summary(datos$fexp))

cat(
  "Suma de factores:",
  sum(datos$fexp),
  "\n"
)

# Esta suma representa el universo expandido
# de los registros disponibles.
# No equivale necesariamente a la poblacion total.

# =========================================================
# 8. VERIFICAR FILAS IDENTICAS
# =========================================================

cat("\n===== FILAS IDENTICAS =====\n")

filas_identicas <- sum(
  duplicated(datos)
)

print(filas_identicas)

# Se conservan todas las observaciones.
# No existen identificadores para validar duplicados.

# =========================================================
# 9. PREPARAR BASE PROVISIONAL
# =========================================================

base_provisional <- datos |>
  select(
    all_of(setdiff(
      requeridas,
      "entradas_turismo"
    ))
  ) |>
  mutate(
    provincia = trimws(provincia),
    educacion = factor(educacion)
  )

stopifnot(
  nrow(base_provisional) == n_original,
  !anyNA(base_provisional),
  all(nzchar(base_provisional$provincia))
)

# =========================================================
# 10. VALIDAR INFORMACION TURISTICA
# =========================================================

cat("\n===== CONSISTENCIA TURISTICA =====\n")

stopifnot(
  all(is.finite(base_provisional$establecimientos)),
  all(is.finite(base_provisional$alojamiento)),
  all(base_provisional$establecimientos > 0),
  all(base_provisional$alojamiento > 0)
)

consistencia <- base_provisional |>
  group_by(provincia) |>
  summarise(
    n_establecimientos = n_distinct(
      establecimientos
    ),
    n_alojamientos = n_distinct(
      alojamiento
    ),
    .groups = "drop"
  )

print(consistencia, n = Inf)

stopifnot(
  all(consistencia$n_establecimientos == 1),
  all(consistencia$n_alojamientos == 1)
)

# =========================================================
# 11. CREAR BASE TURISTICA PROVINCIAL
# =========================================================

turismo_provincial <- base_provisional |>
  distinct(
    provincia,
    establecimientos,
    alojamiento
  ) |>
  arrange(provincia)

stopifnot(
  !anyDuplicated(turismo_provincial$provincia),
  nrow(turismo_provincial) == 24
)

print(turismo_provincial, n = Inf)

write.csv(
  turismo_provincial,
  "resultados/tablas/turismo_provincial_preliminar.csv",
  row.names = FALSE
)

# =========================================================
# 12. RELACION ENTRE ESTABLECIMIENTOS Y ALOJAMIENTO
# =========================================================

cat("\n===== CORRELACION TURISTICA =====\n")

correlacion <- cor(
  log(turismo_provincial$establecimientos),
  log(turismo_provincial$alojamiento)
)

print(correlacion)

cat(
  "Provincias con alojamiento superior al total:",
  sum(
    turismo_provincial$alojamiento >
      turismo_provincial$establecimientos
  ),
  "\n"
)

# Una correlacion elevada puede sugerir redundancia.
# La definicion de las fuentes debe verificarse.

# =========================================================
# 13. INDICADOR EXPLORATORIO DE OFERTA TURISTICA
# =========================================================

turismo_provincial <- turismo_provincial |>
  mutate(
    log_establecimientos = log(
      establecimientos
    ),
    
    indice_oferta_preliminar = as.numeric(
      scale(log_establecimientos)
    ),
    
    log_alojamiento = log(
      alojamiento
    )
  )

stopifnot(
  all(is.finite(
    turismo_provincial$indice_oferta_preliminar
  ))
)

# El indicador se estandariza entre las 24 provincias,
# no entre las 161906 observaciones individuales.

# Mide el volumen relativo de oferta registrada.
# No es todavia un indicador per capita ni de crecimiento.

# =========================================================
# 14. UNIR INFORMACION PROVINCIAL E INDIVIDUAL
# =========================================================

base_provisional <- base_provisional |>
  left_join(
    turismo_provincial |>
      select(
        provincia,
        log_establecimientos,
        indice_oferta_preliminar,
        log_alojamiento
      ),
    by = "provincia",
    relationship = "many-to-one"
  )

stopifnot(
  nrow(base_provisional) == n_original,
  !anyNA(base_provisional)
)

cat("\n===== UNION VALIDADA =====\n")

cat(
  "Observaciones antes:",
  n_original,
  "\n"
)

cat(
  "Observaciones despues:",
  nrow(base_provisional),
  "\n"
)

# =========================================================
# 15. INDICADOR LABORAL NACIONAL PONDERADO
# =========================================================

cat("\n===== PROPORCION NACIONAL PRELIMINAR =====\n")

nacional <- weighted.mean(
  base_provisional$calidad_empleo,
  base_provisional$fexp
)

nacional_sin_ponderar <- mean(
  base_provisional$calidad_empleo
)

tabla_nacional <- data.frame(
  observaciones = nrow(base_provisional),
  porcentaje_sin_ponderar =
    nacional_sin_ponderar * 100,
  porcentaje_ponderado =
    nacional * 100
)

print(tabla_nacional)

write.csv(
  tabla_nacional,
  "resultados/tablas/nacional_preliminar.csv",
  row.names = FALSE
)

# No equivale necesariamente a la tasa oficial
# de empleo adecuado publicada por el INEC.

# =========================================================
# 16. INDICADORES PROVINCIALES PONDERADOS
# =========================================================

provincial <- base_provisional |>
  group_by(provincia) |>
  summarise(
    observaciones = n(),
    
    proporcion_sin_ponderar = mean(
      calidad_empleo
    ),
    
    proporcion_ponderada = weighted.mean(
      calidad_empleo,
      fexp
    ),
    
    suma_factores = sum(fexp),
    
    .groups = "drop"
  ) |>
  left_join(
    turismo_provincial,
    by = "provincia",
    relationship = "one-to-one"
  ) |>
  arrange(desc(proporcion_ponderada))

cat("\n===== RESULTADOS PROVINCIALES =====\n")

print(provincial, n = Inf, width = Inf)

write.csv(
  provincial,
  "resultados/tablas/provincial_preliminar.csv",
  row.names = FALSE
)

# =========================================================
# 17. GRAFICO LABORAL PROVINCIAL
# =========================================================

g1 <- ggplot(
  provincial,
  aes(
    x = proporcion_ponderada,
    y = reorder(
      provincia,
      proporcion_ponderada
    )
  )
) +
  geom_col(
    fill = "#287D8E",
    width = 0.75
  ) +
  geom_vline(
    xintercept = nacional,
    linetype = "dashed",
    colour = "#B54A4A"
  ) +
  geom_text(
    aes(
      label = percent(
        proporcion_ponderada,
        accuracy = 0.1
      )
    ),
    hjust = -0.15,
    size = 3.2
  ) +
  scale_x_continuous(
    labels = label_percent(),
    expand = expansion(
      mult = c(0, 0.18)
    )
  ) +
  labs(
    title = "Indicador laboral por provincia",
    subtitle = "Proporcion ponderada de registros con codigo 1",
    x = "Porcentaje ponderado",
    y = NULL,
    caption = paste(
      "Linea punteada: promedio de la base.",
      "Resultados preliminares, sin validacion",
      "del diseno muestral completo."
    )
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.caption = element_text(hjust = 0)
  )

ggsave(
  "resultados/graficos/empleo_provincial_preliminar.png",
  plot = g1,
  width = 10,
  height = 9,
  dpi = 300
)

print(g1)

# =========================================================
# 18. GRAFICO DE OFERTA TURISTICA
# =========================================================

g2 <- ggplot(
  turismo_provincial,
  aes(
    x = establecimientos,
    y = reorder(
      provincia,
      establecimientos
    )
  )
) +
  geom_col(
    fill = "#39734D",
    width = 0.75
  ) +
  labs(
    title = "Oferta turistica registrada por provincia",
    subtitle = "Numero de establecimientos en la base disponible",
    x = "Establecimientos",
    y = NULL,
    caption = "Fuente y periodo pendientes de validacion."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank()
  )

ggsave(
  "resultados/graficos/oferta_turistica_preliminar.png",
  plot = g2,
  width = 10,
  height = 9,
  dpi = 300
)

print(g2)

# =========================================================
# 19. GRAFICO DE ASOCIACION EXPLORATORIA
# =========================================================

g3 <- ggplot(
  provincial,
  aes(
    x = indice_oferta_preliminar,
    y = proporcion_ponderada
  )
) +
  geom_point(
    colour = "#287D8E",
    size = 3
  ) +
  ggrepel::geom_text_repel(
    aes(label = provincia),
    size = 2.8,
    max.overlaps = Inf,
    seed = 123
  ) +
  scale_y_continuous(
    labels = label_percent()
  ) +
  labs(
    title = "Oferta turistica e indicador laboral",
    subtitle = "Asociacion descriptiva entre provincias",
    x = "Volumen de oferta estandarizado",
    y = "Proporcion laboral ponderada",
    caption = "Analisis exploratorio. No implica causalidad."
  ) +
  theme_minimal(base_size = 11)

ggsave(
  "resultados/graficos/asociacion_preliminar.png",
  plot = g3,
  width = 11,
  height = 8,
  dpi = 300
)

print(g3)

# =========================================================
# 20. GUARDAR BASE PROVISIONAL
# =========================================================

saveRDS(
  base_provisional,
  "datos/procesados/base_provisional.rds"
)

saveRDS(
  turismo_provincial,
  "datos/procesados/turismo_provincial.rds"
)

writexl::write_xlsx(
  base_provisional,
  "datos/procesados/base_provisional.xlsx"
)

# =========================================================
# 21. DOCUMENTAR LIMITACIONES
# =========================================================

limitaciones <- c(
  "# Limitaciones pendientes de resolucion",
  "",
  "- Verificar el periodo de la informacion laboral.",
  "- Verificar el periodo de la informacion turistica.",
  "- Recuperar las fuentes originales.",
  "- Validar la definicion de calidad_empleo.",
  "- Recuperar estratos y UPM de la encuesta.",
  "- Recuperar los identificadores individuales.",
  "- Verificar la variable entradas_turismo.",
  "- Incorporar la poblacion provincial oficial.",
  "- Validar las categorias de educacion.",
  "- No interpretar los resultados como causales.",
  "- No presentar resultados preliminares como definitivos."
)

writeLines(
  limitaciones,
  "documentacion/limitaciones.md"
)

# =========================================================
# 22. REGISTRO DE REPRODUCCION
# =========================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo_02.txt"
)

# =========================================================
# 23. FINALIZACION
# =========================================================

cat("\n========================================\n")
cat("SCRIPT 02 COMPLETADO CORRECTAMENTE\n")
cat("Observaciones:", nrow(base_provisional), "\n")
cat("Provincias:", nrow(turismo_provincial), "\n")
cat("Filas identicas conservadas:", filas_identicas, "\n")
cat("BASE ORIGINAL SIN MODIFICACIONES\n")
cat("RESULTADOS PRELIMINARES GENERADOS\n")
cat("========================================\n")
