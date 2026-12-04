
# =========================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =========================================================
# SCRIPT 03: TRAZABILIDAD Y VALIDACION DE FUENTES
# =========================================================

library(readxl)
library(dplyr)
library(janitor)

# =========================================================
# 1. CONFIGURACION
# =========================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "documentacion",
  "datos/originales",
  "datos/procesados",
  "resultados/auditoria"
)

for (carpeta in carpetas) {
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# =========================================================
# 2. VERIFICAR LOS SCRIPTS ANTERIORES
# =========================================================

cat("\n===== VERIFICACION DE SCRIPTS =====\n")

scripts <- c(
  "scripts/01_auditoria_datos.R",
  "scripts/02_preparacion_base.R"
)

revision_scripts <- data.frame(
  archivo = scripts,
  existe = file.exists(scripts),
  bytes = file.info(scripts)$size
)

print(revision_scripts)

if (any(!file.exists(scripts)) ||
    any(file.info(scripts)$size == 0, na.rm = TRUE)) {
  
  warning(
    "Hay scripts anteriores vacios o sin guardar."
  )
  
}

# =========================================================
# 3. VERIFICAR RESULTADOS ANTERIORES
# =========================================================

archivos <- c(
  "datos/BASE DE DATOS.xlsx",
  "datos/procesados/base_provisional.rds",
  "datos/procesados/turismo_provincial.rds",
  "resultados/tablas/nacional_preliminar.csv",
  "resultados/tablas/provincial_preliminar.csv"
)

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =========================================================
# 4. IMPORTAR BASE PROVISIONAL
# =========================================================

base <- readRDS(
  "datos/procesados/base_provisional.rds"
)

turismo <- readRDS(
  "datos/procesados/turismo_provincial.rds"
)

stopifnot(
  nrow(base) == 161906,
  nrow(turismo) == 24,
  !anyDuplicated(turismo$provincia)
)

# =========================================================
# 5. BUSCAR FUENTES EN EL MANUSCRITO ORIGINAL
# =========================================================

cat("\n===== BUSQUEDA DE FUENTES Y PERIODOS =====\n")

documentos <- unique(c(
  
  list.files(
    "capitulos",
    pattern = "\\.qmd$",
    recursive = TRUE,
    full.names = TRUE
  ),
  
  list.files(
    "respaldo",
    pattern = "\\.qmd$",
    recursive = TRUE,
    full.names = TRUE
  ),
  
  "index.qmd",
  "README.md",
  "summary.qmd"
  
))

documentos <- documentos[
  file.exists(documentos)
]

patron <- paste(
  "ENEMDU",
  "INEC",
  "MINTUR",
  "Ministerio de Turismo",
  "Catastro",
  "microdatos",
  "condact",
  "fexp",
  "estrato",
  "UPM",
  "empleo adecuado",
  "read_excel",
  "read_csv",
  "read_dta",
  "left_join",
  "base_final",
  "202[0-6]",
  sep = "|"
)

hallazgos <- data.frame(
  archivo = character(),
  linea = integer(),
  contenido = character()
)

for (archivo in documentos) {
  
  texto <- readLines(
    archivo,
    warn = FALSE
  )
  
  posiciones <- grep(
    patron,
    texto,
    ignore.case = TRUE
  )
  
  if (length(posiciones) > 0) {
    
    hallazgos <- rbind(
      hallazgos,
      data.frame(
        archivo = archivo,
        linea = posiciones,
        contenido = trimws(
          texto[posiciones]
        )
      )
    )
    
  }
}

write.csv(
  hallazgos,
  "resultados/auditoria/fuentes_detectadas.csv",
  row.names = FALSE
)

print(
  head(hallazgos, 100),
  row.names = FALSE
)

# Los anios detectados en la literatura no
# necesariamente corresponden al periodo de estudio.

# =========================================================
# 6. BUSCAR ARCHIVOS ORIGINALES
# =========================================================

cat("\n===== INVENTARIO DE BASES DISPONIBLES =====\n")

archivos_datos <- list.files(
  "datos",
  recursive = TRUE,
  full.names = TRUE
)

inventario <- data.frame(
  
  archivo = archivos_datos,
  
  peso_MB = round(
    file.info(archivos_datos)$size / 1024^2,
    3
  ),
  
  md5 = unname(
    tools::md5sum(archivos_datos)
  )
)

print(inventario)

write.csv(
  inventario,
  "resultados/auditoria/inventario_fuentes.csv",
  row.names = FALSE
)

# =========================================================
# 7. RECUPERAR ENTRADAS TURISTICAS NUMERICAS
# =========================================================

ruta <- "datos/BASE DE DATOS.xlsx"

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

entradas <- read_excel(
  ruta,
  sheet = "Sheet1",
  col_types = tipos
) |>
  clean_names() |>
  mutate(
    provincia = trimws(provincia),
    entradas_turismo = trimws(
      entradas_turismo
    )
  )

validos <- !is.na(
  entradas$entradas_turismo
)

stopifnot(
  all(grepl(
    "^[0-9]+$",
    entradas$entradas_turismo[validos]
  ))
)

entradas <- entradas |>
  mutate(
    entradas_turismo = as.numeric(
      entradas_turismo
    )
  )

# =========================================================
# 8. VERIFICAR CONSISTENCIA POR PROVINCIA
# =========================================================

entradas_prov <- entradas |>
  group_by(provincia) |>
  summarise(
    
    valores_distintos = n_distinct(
      entradas_turismo,
      na.rm = TRUE
    ),
    
    entradas_turismo = if (
      all(is.na(entradas_turismo))
    ) {
      NA_real_
    } else {
      first(
        entradas_turismo[
          !is.na(entradas_turismo)
        ]
      )
    },
    
    .groups = "drop"
  )

stopifnot(
  all(entradas_prov$valores_distintos <= 1),
  !anyDuplicated(entradas_prov$provincia)
)

cat("\n===== ENTRADAS RECUPERADAS =====\n")

print(entradas_prov, n = Inf)

cat(
  "Provincias con datos:",
  sum(!is.na(
    entradas_prov$entradas_turismo
  )),
  "\n"
)

cat(
  "Provincias sin datos:",
  sum(is.na(
    entradas_prov$entradas_turismo
  )),
  "\n"
)

# =========================================================
# 9. INTEGRAR BASE TURISTICA
# =========================================================

turismo_revision <- turismo |>
  left_join(
    entradas_prov |>
      select(
        provincia,
        entradas_turismo
      ),
    by = "provincia",
    relationship = "one-to-one"
  )

stopifnot(
  nrow(turismo_revision) == 24
)

write.csv(
  turismo_revision,
  "resultados/auditoria/turismo_revision.csv",
  row.names = FALSE
)

saveRDS(
  turismo_revision,
  "datos/procesados/turismo_revision.rds"
)

# =========================================================
# 10. PREPARAR MATRIZ DE FUENTES
# =========================================================

fuentes <- data.frame(
  
  componente = c(
    "Microdatos laborales",
    "Calidad del empleo",
    "Factores de expansion",
    "Estratos y UPM",
    "Establecimientos turisticos",
    "Alojamiento",
    "Entradas turisticas",
    "Poblacion provincial"
  ),
  
  institucion_por_verificar = c(
    "INEC",
    "INEC",
    "INEC",
    "INEC",
    "Ministerio de Turismo",
    "Ministerio de Turismo",
    "INEC o Ministerio de Turismo",
    "INEC"
  ),
  
  periodo = rep(
    NA_character_,
    8
  ),
  
  version = rep(
    NA_character_,
    8
  ),
  
  archivo_original = rep(
    NA_character_,
    8
  ),
  
  url_original = rep(
    NA_character_,
    8
  ),
  
  estado = rep(
    "Pendiente de verificar",
    8
  )
)

ruta_fuentes <- "documentacion/matriz_fuentes.csv"

if (!file.exists(ruta_fuentes)) {
  
  write.csv(
    fuentes,
    ruta_fuentes,
    row.names = FALSE
  )
  
}

# =========================================================
# 11. PREPARAR PLANTILLA DE POBLACION PROVINCIAL
# =========================================================

poblacion <- turismo |>
  select(provincia) |>
  arrange(provincia) |>
  mutate(
    anio = NA_integer_,
    poblacion = NA_real_,
    fuente = NA_character_,
    version = NA_character_
  )

ruta_poblacion <- paste0(
  "documentacion/",
  "plantilla_poblacion_provincial.csv"
)

if (!file.exists(ruta_poblacion)) {
  
  write.csv(
    poblacion,
    ruta_poblacion,
    row.names = FALSE
  )
  
}

# La plantilla se completara con datos oficiales.
# No se imputan valores poblacionales.

# =========================================================
# 12. DICCIONARIO METODOLOGICO
# =========================================================

diccionario <- data.frame(
  
  variable = c(
    "calidad_empleo",
    "provincia",
    "mujer",
    "edad",
    "urbano",
    "educacion",
    "fexp",
    "establecimientos",
    "alojamiento",
    "entradas_turismo",
    "indice_oferta_preliminar"
  ),
  
  nivel = c(
    "Individual",
    "Territorial",
    "Individual",
    "Individual",
    "Individual",
    "Individual",
    "Muestral",
    "Provincial",
    "Provincial",
    "Provincial",
    "Provincial"
  ),
  
  definicion = c(
    "Indicador binario; definicion pendiente",
    "Provincia registrada",
    "Indicador binario de sexo; validar etiquetas",
    "Edad en anios",
    "Indicador de area; validar etiquetas",
    "Cinco categorias; validar significado",
    "Factor positivo de expansion",
    "Conteo registrado en el Excel",
    "Conteo registrado en el Excel",
    "Entradas numericas; cobertura parcial",
    "Logaritmo de establecimientos estandarizado"
  )
)

write.csv(
  diccionario,
  "documentacion/diccionario_metodologico.csv",
  row.names = FALSE
)

# =========================================================
# 13. VERIFICAR CONFIGURACION DE QUARTO
# =========================================================

cat("\n===== CONFIGURACION ACTUAL DE QUARTO =====\n")

config <- yaml::read_yaml(
  "_quarto.yml"
)

print(config)

cat("\n===== CAPITULOS ACTUALES =====\n")

print(list.files(
  "capitulos",
  pattern = "\\.qmd$"
))

# =========================================================
# 14. IDENTIFICAR REFERENCIAS EXISTENTES
# =========================================================

cat("\n===== BIBLIOGRAFIA ACTUAL =====\n")

if (file.exists("references.bib")) {
  
  bibliografia <- readLines(
    "references.bib",
    warn = FALSE
  )
  
  cat(
    bibliografia,
    sep = "\n"
  )
  
}

# =========================================================
# 15. FINALIZACION
# =========================================================

cat("\n========================================\n")
cat("SCRIPT 03 COMPLETADO\n")
cat("ENTRADAS TURISTICAS RECUPERADAS\n")
cat("MATRIZ DE FUENTES CREADA\n")
cat("DICCIONARIO METODOLOGICO CREADO\n")
cat("PLANTILLA POBLACIONAL CREADA\n")
cat("NO SE MODIFICARON LOS CAPITULOS\n")
cat("NO SE MODIFICO EL EXCEL ORIGINAL\n")
cat("========================================\n")
