
# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =====================================================
# SCRIPT 05B: VALIDACION DE ENTRADAS TURISTICAS
# ESI 2025 - INEC
# =====================================================

library(readr)
library(dplyr)
library(stringr)

# =====================================================
# 1. CONFIGURACION
# =====================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "datos/procesados",
  "resultados/auditoria",
  "resultados/tablas"
)

for (carpeta in carpetas) {
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# =====================================================
# 2. VERIFICAR ARCHIVOS NECESARIOS
# =====================================================

ruta_esi <- "datos/originales/ESI/ESI2025.csv"

ruta_referencia <-
  "datos/procesados/turismo_revision.rds"

stopifnot(
  file.exists(ruta_esi),
  file.exists(ruta_referencia)
)

# =====================================================
# 3. IMPORTAR VARIABLES NECESARIAS
# =====================================================

ESI2025 <- readr::read_csv(
  ruta_esi,
  col_select = c(
    tip_movi,
    tip_naci,
    mot_viam,
    pro_jefm
  ),
  col_types = cols(
    .default = col_character()
  ),
  show_col_types = FALSE
)

cat("\n===== ESI 2025 ORIGINAL =====\n")

cat(
  "Observaciones:",
  nrow(ESI2025),
  "\n"
)

cat(
  "Variables:",
  ncol(ESI2025),
  "\n"
)

stopifnot(
  nrow(readr::problems(ESI2025)) == 0
)

# =====================================================
# 4. VALIDAR DATOS FALTANTES
# =====================================================

revision <- data.frame(
  
  variable = names(ESI2025),
  
  faltantes = sapply(
    ESI2025,
    function(x) sum(is.na(x))
  )
  
)

print(revision, row.names = FALSE)

write.csv(
  revision,
  "resultados/auditoria/variables_esi.csv",
  row.names = FALSE
)

# =====================================================
# 5. AGREGAR INFORMACION PARA REDUCIR MEMORIA
# =====================================================

# Se resumen los registros segun las cuatro variables.
# Esto evita crear varias bases de millones de filas.

total_original <- nrow(ESI2025)

esi_resumen <- ESI2025 |>
  count(
    tip_movi,
    tip_naci,
    mot_viam,
    pro_jefm,
    name = "registros"
  )

stopifnot(
  sum(esi_resumen$registros) ==
    total_original
)

rm(ESI2025)

invisible(gc())

# =====================================================
# 6. REPRODUCIR LOS FILTROS ORIGINALES
# =====================================================

esi_entradas <- esi_resumen |>
  filter(
    tip_movi == "Entrada"
  )

esi_extranjeros <- esi_entradas |>
  filter(
    tip_naci == "Extranjero"
  )

esi_turismo <- esi_extranjeros |>
  filter(
    mot_viam == "Turismo"
  )

# =====================================================
# 7. DOCUMENTAR LOS FILTROS
# =====================================================

flujo <- data.frame(
  
  etapa = c(
    "Base original",
    "Entradas internacionales",
    "Entradas de extranjeros",
    "Entradas de extranjeros por turismo"
  ),
  
  observaciones = c(
    total_original,
    sum(esi_entradas$registros),
    sum(esi_extranjeros$registros),
    sum(esi_turismo$registros)
  )
  
)

flujo$porcentaje_original <-
  flujo$observaciones /
  total_original * 100

cat("\n===== FILTROS DE LA ESI =====\n")

print(
  flujo,
  row.names = FALSE
)

write.csv(
  flujo,
  "resultados/auditoria/filtros_esi_2025.csv",
  row.names = FALSE
)

# =====================================================
# 8. HOMOLOGAR PROVINCIAS
# =====================================================

limpiar_provincia <- function(x) {
  
  x |>
    as.character() |>
    str_squish() |>
    str_to_lower(locale = "es") |>
    stringi::stri_trans_general("Latin-ASCII")
  
}

# =====================================================
# 9. CONSTRUIR ENTRADAS TURISTICAS PROVINCIALES
# =====================================================

demanda_turistica <- esi_turismo |>
  mutate(
    clave_provincia = limpiar_provincia(
      pro_jefm
    )
  ) |>
  group_by(clave_provincia) |>
  summarise(
    
    entradas_reconstruidas = sum(
      registros
    ),
    
    .groups = "drop"
    
  )

stopifnot(
  !anyNA(demanda_turistica$clave_provincia),
  
  all(nzchar(
    demanda_turistica$clave_provincia
  )),
  
  !anyDuplicated(
    demanda_turistica$clave_provincia
  ),
  
  sum(demanda_turistica$entradas_reconstruidas) ==
    sum(esi_turismo$registros)
)

cat("\n===== ENTRADAS RECONSTRUIDAS =====\n")

print(
  demanda_turistica,
  n = Inf
)

# =====================================================
# 10. IMPORTAR REFERENCIA ANTERIOR
# =====================================================

turismo_anterior <- readRDS(
  ruta_referencia
)

referencia <- turismo_anterior |>
  select(
    provincia,
    entradas_turismo
  ) |>
  mutate(
    
    clave_provincia = limpiar_provincia(
      provincia
    )
    
  )

stopifnot(
  nrow(referencia) == 24,
  !anyDuplicated(
    referencia$clave_provincia
  )
)

# =====================================================
# 11. VALIDAR CORRESPONDENCIA TERRITORIAL
# =====================================================

sin_correspondencia <- demanda_turistica |>
  anti_join(
    referencia,
    by = "clave_provincia"
  )

cat("\n===== PROVINCIAS SIN CORRESPONDENCIA =====\n")

print(sin_correspondencia)

stopifnot(
  nrow(sin_correspondencia) == 0
)

# =====================================================
# 12. COMPARAR CON EL EXCEL ANTERIOR
# =====================================================

comparacion <- referencia |>
  left_join(
    
    demanda_turistica,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  mutate(
    
    diferencia =
      entradas_reconstruidas -
      entradas_turismo,
    
    estado = case_when(
      
      is.na(entradas_turismo) &
        is.na(entradas_reconstruidas) ~
        "Sin registros tras el filtro",
      
      is.na(entradas_turismo) &
        !is.na(entradas_reconstruidas) ~
        "Dato recuperado",
      
      !is.na(entradas_turismo) &
        is.na(entradas_reconstruidas) ~
        "Dato anterior no reproducido",
      
      diferencia == 0 ~
        "Coincide",
      
      TRUE ~
        "Diferencia detectada"
      
    )
    
  ) |>
  arrange(
    desc(entradas_reconstruidas)
  )

cat("\n===== COMPARACION PROVINCIAL =====\n")

print(
  comparacion,
  n = Inf,
  width = Inf
)

write.csv(
  comparacion,
  "resultados/auditoria/comparacion_esi_2025.csv",
  row.names = FALSE
)

# =====================================================
# 13. REVISAR AZUAY Y COTOPAXI
# =====================================================

# Estas provincias aparecen en la ESI original,
# pero no en las entradas turisticas del Excel anterior.

revision_provincias <- esi_resumen |>
  filter(
    
    pro_jefm %in% c(
      "Azuay",
      "Cotopaxi"
    )
    
  ) |>
  arrange(
    pro_jefm,
    tip_movi,
    tip_naci,
    mot_viam
  )

cat("\n===== REVISION AZUAY Y COTOPAXI =====\n")

print(
  revision_provincias,
  n = Inf,
  width = Inf
)

write.csv(
  revision_provincias,
  "resultados/auditoria/revision_azuay_cotopaxi.csv",
  row.names = FALSE
)

# =====================================================
# 14. REVISAR COBERTURA MIGRATORIA
# =====================================================

cobertura_migratoria <- esi_resumen |>
  mutate(
    clave_provincia = limpiar_provincia(
      pro_jefm
    )
  ) |>
  group_by(clave_provincia) |>
  summarise(
    
    movimientos_totales = sum(
      registros
    ),
    
    .groups = "drop"
    
  )

cobertura <- referencia |>
  select(
    provincia,
    clave_provincia
  ) |>
  left_join(
    
    cobertura_migratoria,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  left_join(
    
    demanda_turistica,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  mutate(
    
    situacion = case_when(
      
      is.na(movimientos_totales) ~
        "Sin movimientos registrados en ESI",
      
      is.na(entradas_reconstruidas) ~
        "Con movimientos pero sin entradas filtradas",
      
      TRUE ~
        "Con entradas turisticas registradas"
      
    )
    
  )

cat("\n===== COBERTURA MIGRATORIA =====\n")

print(
  cobertura,
  n = Inf,
  width = Inf
)

write.csv(
  cobertura,
  "resultados/auditoria/cobertura_migratoria.csv",
  row.names = FALSE
)

# =====================================================
# 15. CREAR BASE PROVINCIAL ESI
# =====================================================

esi_provincial <- comparacion |>
  select(
    provincia,
    clave_provincia,
    entradas_reconstruidas
  ) |>
  rename(
    
    entradas_turismo =
      entradas_reconstruidas
    
  )

stopifnot(
  nrow(esi_provincial) == 24,
  
  !anyDuplicated(
    esi_provincial$clave_provincia
  ),
  
  sum(
    esi_provincial$entradas_turismo,
    na.rm = TRUE
  ) == sum(esi_turismo$registros)
)

# No se reemplazan los NA por cero.
# Las entradas corresponden a jefaturas migratorias.
# No representan visitas efectivas al destino.

# =====================================================
# 16. GUARDAR BASE RECONSTRUIDA
# =====================================================

saveRDS(
  esi_provincial,
  "datos/procesados/esi_provincial_2025.rds"
)

write.csv(
  esi_provincial,
  "resultados/tablas/esi_provincial_2025.csv",
  row.names = FALSE
)

# =====================================================
# 17. REGISTRAR FUENTE
# =====================================================

fuente <- data.frame(
  
  institucion = "INEC",
  
  fuente = "Entradas y Salidas Internacionales",
  
  periodo = 2025,
  
  archivo = ruta_esi,
  
  observaciones = total_original,
  
  peso_MB = round(
    file.info(ruta_esi)$size / 1024^2,
    3
  ),
  
  md5 = unname(
    tools::md5sum(ruta_esi)
  )
  
)

write.csv(
  fuente,
  "resultados/auditoria/fuente_esi_2025.csv",
  row.names = FALSE
)

# =====================================================
# 18. REGISTRAR VERSIONES DEL SOFTWARE
# =====================================================

capture.output(
  
  sessionInfo(),
  
  file =
    "resultados/auditoria/sessionInfo_05b.txt"
  
)

# =====================================================
# 19. VALIDACION FINAL
# =====================================================

cat("\n===== ESTADO DE LA RECONSTRUCCION =====\n")

print(
  table(comparacion$estado)
)

cat(
  "Total de movimientos originales:",
  total_original,
  "\n"
)

cat(
  "Total de entradas de extranjeros por turismo:",
  sum(esi_turismo$registros),
  "\n"
)

cat(
  "Provincias con movimientos migratorios:",
  nrow(cobertura_migratoria),
  "\n"
)

cat(
  "Provincias con entradas turisticas:",
  sum(!is.na(
    esi_provincial$entradas_turismo
  )),
  "\n"
)

cat(
  "Provincias sin entradas tras el filtro:",
  sum(is.na(
    esi_provincial$entradas_turismo
  )),
  "\n"
)

cat(
  "Provincias con datos coincidentes:",
  sum(comparacion$estado == "Coincide"),
  "\n"
)

# =====================================================
# 20. FINALIZACION
# =====================================================

stopifnot(
  file.exists(
    "datos/procesados/esi_provincial_2025.rds"
  )
)

cat("\n====================================\n")
cat("SCRIPT 05B COMPLETADO CORRECTAMENTE\n")
cat("ENTRADAS TURISTICAS RECONSTRUIDAS\n")
cat("BASE PROVINCIAL GUARDADA\n")
cat("COBERTURA MIGRATORIA VALIDADA\n")
cat("ARCHIVO ORIGINAL SIN MODIFICACIONES\n")
cat("====================================\n")
