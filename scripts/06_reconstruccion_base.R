
# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# =====================================================
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# SCRIPT 06: RECONSTRUCCION DE LA BASE INTEGRADA
# =====================================================

library(dplyr)
library(readxl)
library(janitor)
library(stringr)

# =====================================================
# 1. CONFIGURACION
# =====================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "datos/procesados",
  "resultados/auditoria",
  "resultados/tablas",
  "documentacion"
)

for (carpeta in carpetas) {
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

# =====================================================
# 2. VERIFICAR BASES RECONSTRUIDAS
# =====================================================

archivos <- c(
  "datos/procesados/base_laboral_reconstruida.rds",
  "datos/procesados/base_diseno_completa.rds",
  "datos/procesados/oferta_turistica_reconstruida.rds",
  "datos/procesados/esi_provincial_2025.rds",
  "resultados/auditoria/cobertura_migratoria.csv"
)

cat("\n===== VERIFICACION DE BASES =====\n")

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =====================================================
# 3. IMPORTAR BASES
# =====================================================

base_laboral <- readRDS(archivos[1])

base_diseno <- readRDS(archivos[2])

oferta <- readRDS(archivos[3])

esi <- readRDS(archivos[4])

cobertura_esi <- read.csv(
  archivos[5],
  stringsAsFactors = FALSE
)

cat("\n===== DIMENSIONES ORIGINALES =====\n")

cat("Base laboral:", nrow(base_laboral), "\n")

cat("Base completa:", nrow(base_diseno), "\n")

cat("Oferta provincial:", nrow(oferta), "\n")

cat("ESI provincial:", nrow(esi), "\n")

stopifnot(
  nrow(base_laboral) == 161906,
  nrow(base_diseno) == 334786,
  nrow(oferta) == 24,
  nrow(esi) == 24,
  !anyDuplicated(base_laboral$id_persona),
  !anyDuplicated(base_diseno$id_persona)
)

# =====================================================
# 4. FUNCIONES DE LIMPIEZA
# =====================================================

limpiar_texto <- function(x) {
  
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower(locale = "es") |>
    stringi::stri_trans_general("Latin-ASCII")
  
}

limpiar_id <- function(x) {
  
  x <- trimws(as.character(x))
  
  x[x == ""] <- NA_character_
  
  x
}

# =====================================================
# 5. IMPORTAR CATASTRO ORIGINAL
# =====================================================

ruta_catastro <- paste0(
  "datos/originales/MINTUR/",
  "1era-quincena-febrero-catastro-",
  "nacional-2025-banecuador.xlsx"
)

stopifnot(file.exists(ruta_catastro))

cabecera <- read_excel(
  ruta_catastro,
  sheet = "Hoja1",
  n_max = 0
)

nombres <- make_clean_names(
  names(cabecera)
)

variables_catastro <- c(
  "ruc",
  "codigo_de_establecimiento_ruc",
  "numero_de_registro",
  "provincia",
  "actividad_modalidad",
  "clasificacion",
  "estado_registro_del_establecimiento"
)

stopifnot(
  all(variables_catastro %in% nombres)
)

tipos <- ifelse(
  nombres %in% variables_catastro,
  "text",
  "skip"
)

catastro <- read_excel(
  ruta_catastro,
  sheet = "Hoja1",
  col_types = tipos
) |>
  clean_names()

cat("\n===== CATASTRO ORIGINAL =====\n")

cat("Registros:", nrow(catastro), "\n")

stopifnot(nrow(catastro) == 30051)

# =====================================================
# 6. CONSTRUIR IDENTIFICADORES CANDIDATOS
# =====================================================

catastro <- catastro |>
  mutate(
    
    clave_provincia =
      limpiar_texto(provincia),
    
    ruc_limpio =
      limpiar_id(ruc),
    
    codigo_limpio =
      limpiar_id(
        codigo_de_establecimiento_ruc
      ),
    
    registro_limpio =
      limpiar_id(numero_de_registro),
    
    actividad =
      limpiar_texto(actividad_modalidad),
    
    estado =
      limpiar_texto(
        estado_registro_del_establecimiento
      ),
    
    id_establecimiento = if_else(
      
      !is.na(ruc_limpio) &
        !is.na(codigo_limpio),
      
      paste(
        ruc_limpio,
        codigo_limpio,
        sep = "_"
      ),
      
      NA_character_
      
    ),
    
    ratificado =
      estado %in% "ratificado",
    
    es_alojamiento =
      actividad %in% "alojamiento"
    
  )

# =====================================================
# 7. AUDITAR IDENTIFICADORES
# =====================================================

auditar_id <- function(x, nombre) {
  
  validos <- x[
    !is.na(x) & nzchar(x)
  ]
  
  data.frame(
    
    identificador = nombre,
    
    registros_totales = length(x),
    
    faltantes =
      length(x) - length(validos),
    
    distintos =
      n_distinct(validos),
    
    repeticiones =
      sum(duplicated(validos))
    
  )
  
}

auditoria_identificadores <- bind_rows(
  
  auditar_id(
    catastro$ruc_limpio,
    "RUC"
  ),
  
  auditar_id(
    catastro$codigo_limpio,
    "Codigo de establecimiento"
  ),
  
  auditar_id(
    catastro$id_establecimiento,
    "RUC + codigo"
  ),
  
  auditar_id(
    catastro$registro_limpio,
    "Numero de registro"
  )
  
)

cat("\n===== AUDITORIA DE IDENTIFICADORES =====\n")

print(
  auditoria_identificadores,
  row.names = FALSE
)

write.csv(
  auditoria_identificadores,
  "resultados/auditoria/identificadores_catastro.csv",
  row.names = FALSE
)

# =====================================================
# 8. VALIDAR IDENTIFICADORES REPETIDOS
# =====================================================

revisar_id <- function(base, variable) {
  
  base |>
    filter(
      !is.na(.data[[variable]])
    ) |>
    group_by(
      .data[[variable]]
    ) |>
    summarise(
      
      registros = n(),
      
      provincias_distintas =
        n_distinct(
          clave_provincia,
          na.rm = TRUE
        ),
      
      actividades_distintas =
        n_distinct(
          actividad,
          na.rm = TRUE
        ),
      
      estados_distintos =
        n_distinct(
          estado,
          na.rm = TRUE
        ),
      
      .groups = "drop"
      
    )
  
}

revision_compuesto <- revisar_id(
  catastro,
  "id_establecimiento"
)

revision_registro <- revisar_id(
  catastro,
  "registro_limpio"
)

resumen_id <- function(base, nombre) {
  
  data.frame(
    
    identificador = nombre,
    
    identificadores_repetidos =
      sum(base$registros > 1),
    
    en_varias_provincias =
      sum(base$provincias_distintas > 1),
    
    con_varias_actividades =
      sum(base$actividades_distintas > 1),
    
    con_varios_estados =
      sum(base$estados_distintos > 1)
    
  )
  
}

revision_conflictos <- bind_rows(
  
  resumen_id(
    revision_compuesto,
    "RUC + codigo"
  ),
  
  resumen_id(
    revision_registro,
    "Numero de registro"
  )
  
)

cat("\n===== REVISION DE REPETICIONES =====\n")

print(
  revision_conflictos,
  row.names = FALSE
)

write.csv(
  revision_conflictos,
  "resultados/auditoria/conflictos_identificadores.csv",
  row.names = FALSE
)

# No se publican los RUC individuales.
# No se eliminan registros automaticamente.
# Los identificadores siguen siendo candidatos.

# =====================================================
# 9. VERIFICAR FORMATO DEL RUC
# =====================================================

revision_ruc <- data.frame(
  
  registros = nrow(catastro),
  
  ruc_faltante =
    sum(is.na(catastro$ruc_limpio)),
  
  ruc_con_13_digitos =
    sum(
      grepl(
        "^[0-9]{13}$",
        catastro$ruc_limpio
      ),
      na.rm = TRUE
    )
  
)

cat("\n===== FORMATO DEL RUC =====\n")

print(revision_ruc)

write.csv(
  revision_ruc,
  "resultados/auditoria/formato_ruc.csv",
  row.names = FALSE
)

# =====================================================
# 10. CONSTRUIR INDICADORES DE OFERTA TURISTICA
# =====================================================

oferta_auditada <- catastro |>
  group_by(clave_provincia) |>
  summarise(
    
    registros_catastro = n(),
    
    registros_ratificados =
      sum(ratificado),
    
    registros_pendientes =
      sum(
        estado == "pendiente de inspeccion",
        na.rm = TRUE
      ),
    
    alojamiento_total =
      sum(es_alojamiento),
    
    alojamiento_ratificado =
      sum(
        es_alojamiento & ratificado
      ),
    
    establecimientos_id_distinto =
      n_distinct(
        id_establecimiento,
        na.rm = TRUE
      ),
    
    establecimientos_id_ratificado =
      n_distinct(
        id_establecimiento[ratificado],
        na.rm = TRUE
      ),
    
    registros_id_distinto =
      n_distinct(
        registro_limpio,
        na.rm = TRUE
      ),
    
    registros_id_ratificado =
      n_distinct(
        registro_limpio[ratificado],
        na.rm = TRUE
      ),
    
    alojamiento_id_ratificado =
      n_distinct(
        id_establecimiento[
          ratificado & es_alojamiento
        ],
        na.rm = TRUE
      ),
    
    faltantes_id_establecimiento =
      sum(is.na(id_establecimiento)),
    
    .groups = "drop"
    
  )

stopifnot(
  nrow(oferta_auditada) == 24,
  !anyDuplicated(
    oferta_auditada$clave_provincia
  )
)

cat("\n===== OFERTA TURISTICA AUDITADA =====\n")

print(
  oferta_auditada,
  n = Inf,
  width = Inf
)

write.csv(
  oferta_auditada,
  "resultados/auditoria/oferta_catastro_auditada.csv",
  row.names = FALSE
)

# =====================================================
# 11. VALIDAR TOTALES DEL CATASTRO
# =====================================================

stopifnot(
  
  sum(
    oferta_auditada$registros_catastro
  ) == 30051,
  
  sum(
    oferta_auditada$registros_ratificados
  ) == 29328,
  
  sum(
    oferta_auditada$registros_pendientes
  ) == 723,
  
  sum(
    oferta_auditada$alojamiento_total
  ) == 5284,
  
  sum(
    oferta_auditada$alojamiento_ratificado
  ) == 5158
  
)

cat("\nTOTALES DEL CATASTRO VALIDADOS\n")

# =====================================================
# 12. VALIDAR CLAVES PROVINCIALES
# =====================================================

stopifnot(
  
  !anyNA(oferta$clave_provincia),
  
  !anyNA(esi$clave_provincia),
  
  !anyDuplicated(oferta$clave_provincia),
  
  !anyDuplicated(esi$clave_provincia),
  
  !anyDuplicated(
    cobertura_esi$clave_provincia
  ),
  
  setequal(
    oferta$clave_provincia,
    esi$clave_provincia
  ),
  
  setequal(
    oferta$clave_provincia,
    oferta_auditada$clave_provincia
  ),
  
  setequal(
    oferta$clave_provincia,
    cobertura_esi$clave_provincia
  )
  
)

# =====================================================
# 13. INTEGRAR INFORMACION TURISTICA PROVINCIAL
# =====================================================

turismo_provincial <- oferta |>
  
  left_join(
    
    oferta_auditada,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  
  left_join(
    
    esi |>
      select(
        clave_provincia,
        entradas_turismo
      ),
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  
  left_join(
    
    cobertura_esi |>
      select(
        clave_provincia,
        movimientos_totales,
        situacion
      ),
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  )

stopifnot(
  
  nrow(turismo_provincial) == 24,
  
  !anyNA(
    turismo_provincial$establecimientos
  ),
  
  !anyNA(
    turismo_provincial$alojamiento
  ),
  
  !anyNA(
    turismo_provincial$situacion
  ),
  
  all(
    turismo_provincial$establecimientos ==
      turismo_provincial$registros_catastro
  ),
  
  all(
    turismo_provincial$alojamiento ==
      turismo_provincial$alojamiento_total
  ),
  
  sum(
    turismo_provincial$entradas_turismo,
    na.rm = TRUE
  ) == 778483
  
)

cat("\n===== BASE TURISTICA PROVINCIAL =====\n")

print(
  turismo_provincial,
  n = Inf,
  width = Inf
)

# =====================================================
# 14. PREPARAR UNION CON ENEMDU
# =====================================================

turismo_union <- turismo_provincial |>
  select(-provincia)

sin_correspondencia <- base_laboral |>
  distinct(clave_provincia) |>
  anti_join(
    turismo_union,
    by = "clave_provincia"
  )

cat("\n===== PROVINCIAS SIN CORRESPONDENCIA =====\n")

print(sin_correspondencia)

stopifnot(
  nrow(sin_correspondencia) == 0
)

# =====================================================
# 15. INTEGRAR BASE LABORAL DE OCUPADOS
# =====================================================

base_integrada <- base_laboral |>
  left_join(
    
    turismo_union,
    
    by = "clave_provincia",
    
    relationship = "many-to-one"
    
  )

stopifnot(
  
  nrow(base_integrada) ==
    nrow(base_laboral),
  
  !anyDuplicated(
    base_integrada$id_persona
  ),
  
  !anyNA(
    base_integrada$establecimientos
  ),
  
  !anyNA(
    base_integrada$alojamiento
  )
  
)

cat("\n===== BASE LABORAL INTEGRADA =====\n")

cat(
  "Observaciones:",
  nrow(base_integrada),
  "\n"
)

cat(
  "Variables:",
  ncol(base_integrada),
  "\n"
)

# =====================================================
# 16. INTEGRAR BASE COMPLETA PARA DISENO MUESTRAL
# =====================================================

base_integrada_diseno <- base_diseno |>
  left_join(
    
    turismo_union,
    
    by = "clave_provincia",
    
    relationship = "many-to-one"
    
  )

stopifnot(
  
  nrow(base_integrada_diseno) ==
    nrow(base_diseno),
  
  !anyDuplicated(
    base_integrada_diseno$id_persona
  ),
  
  sum(
    base_integrada_diseno$dominio_ocupados
  ) == nrow(base_integrada)
  
)

dominio <- base_integrada_diseno |>
  filter(dominio_ocupados)

stopifnot(
  setequal(
    dominio$id_persona,
    base_integrada$id_persona
  )
)

cat("\n===== BASE COMPLETA INTEGRADA =====\n")

cat(
  "Registros totales:",
  nrow(base_integrada_diseno),
  "\n"
)

cat(
  "Registros del dominio laboral:",
  nrow(dominio),
  "\n"
)

# =====================================================
# 17. VALIDAR VARIABLES LABORALES
# =====================================================

stopifnot(
  
  all(base_integrada$calidad_empleo %in% 0:1),
  
  all(base_integrada$mujer %in% 0:1),
  
  all(base_integrada$urbano %in% 0:1),
  
  all(base_integrada$educacion %in% 1:5),
  
  all(base_integrada$edad >= 15),
  
  all(base_integrada$edad <= 98),
  
  all(is.finite(base_integrada$fexp)),
  
  all(base_integrada$fexp > 0),
  
  sum(base_integrada$calidad_empleo == 1) ==
    70722
  
)

# =====================================================
# 18. VALIDAR RESULTADO PONDERADO
# =====================================================

porcentaje_anterior <- weighted.mean(
  base_laboral$calidad_empleo,
  base_laboral$fexp
) * 100

porcentaje_integrado <- weighted.mean(
  base_integrada$calidad_empleo,
  base_integrada$fexp
) * 100

stopifnot(
  abs(
    porcentaje_anterior -
      porcentaje_integrado
  ) < 0.000001
)

cat("\n===== VALIDACION DEL EMPLEO =====\n")

cat(
  "Porcentaje ponderado anterior:",
  porcentaje_anterior,
  "\n"
)

cat(
  "Porcentaje ponderado integrado:",
  porcentaje_integrado,
  "\n"
)

# =====================================================
# 19. EDUCACION COMO VARIABLE CATEGORICA
# =====================================================

etiquetas_educacion <- c(
  "Ninguno",
  "Centro de alfabetizacion",
  "Educacion basica",
  "Educacion media/bachillerato",
  "Superior"
)

base_integrada <- base_integrada |>
  mutate(
    
    educacion_factor = factor(
      educacion,
      levels = 1:5,
      labels = etiquetas_educacion
    )
    
  )

base_integrada_diseno <-
  base_integrada_diseno |>
  mutate(
    
    educacion_factor = factor(
      educacion,
      levels = 1:5,
      labels = etiquetas_educacion
    )
    
  )

cat("\n===== NIVELES EDUCATIVOS =====\n")

print(table(
  base_integrada$educacion_factor,
  useNA = "always"
))

# =====================================================
# 20. REVISAR DATOS FALTANTES
# =====================================================

revision_faltantes <- data.frame(
  
  variable = names(base_integrada),
  
  faltantes = sapply(
    
    base_integrada,
    
    function(x) sum(is.na(x))
    
  )
  
)

revision_faltantes$porcentaje <-
  revision_faltantes$faltantes /
  nrow(base_integrada) * 100

cat("\n===== DATOS FALTANTES =====\n")

print(
  revision_faltantes,
  row.names = FALSE
)

write.csv(
  revision_faltantes,
  "resultados/auditoria/faltantes_base_integrada.csv",
  row.names = FALSE
)

# =====================================================
# 21. VALIDAR COBERTURA DE LA ESI
# =====================================================

cobertura_esi_laboral <- base_integrada |>
  summarise(
    
    registros_totales = n(),
    
    con_entradas =
      sum(!is.na(entradas_turismo)),
    
    sin_entradas =
      sum(is.na(entradas_turismo)),
    
    provincias_con_entradas =
      n_distinct(
        clave_provincia[
          !is.na(entradas_turismo)
        ]
      ),
    
    provincias_sin_entradas =
      n_distinct(
        clave_provincia[
          is.na(entradas_turismo)
        ]
      )
    
  )

cat("\n===== COBERTURA ESI EN BASE LABORAL =====\n")

print(
  cobertura_esi_laboral,
  width = Inf
)

write.csv(
  cobertura_esi_laboral,
  "resultados/auditoria/cobertura_esi_laboral.csv",
  row.names = FALSE
)

# No imputar NA con cero.
# La variable no representa visitas al destino.
# No excluir estas observaciones del modelo principal.

# =====================================================
# 22. RESUMEN LABORAL POR PROVINCIA
# =====================================================

resumen_provincial <- base_integrada |>
  group_by(clave_provincia) |>
  summarise(
    
    observaciones = n(),
    
    empleo_adecuado =
      sum(calidad_empleo == 1),
    
    porcentaje_ponderado =
      weighted.mean(
        calidad_empleo,
        fexp
      ) * 100,
    
    suma_factores = sum(fexp),
    
    .groups = "drop"
    
  ) |>
  left_join(
    
    turismo_provincial,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  relocate(provincia)

cat("\n===== RESUMEN PROVINCIAL INTEGRADO =====\n")

print(
  resumen_provincial,
  n = Inf,
  width = Inf
)

write.csv(
  resumen_provincial,
  "resultados/tablas/resumen_provincial_integrado.csv",
  row.names = FALSE
)

# =====================================================
# 23. GUARDAR BASES INTEGRADAS
# =====================================================

saveRDS(
  
  base_integrada,
  
  "datos/procesados/base_integrada_ocupados.rds"
  
)

saveRDS(
  
  base_integrada_diseno,
  
  "datos/procesados/base_integrada_diseno.rds"
  
)

saveRDS(
  
  turismo_provincial,
  
  "datos/procesados/turismo_provincial_integrado.rds"
  
)

write.csv(
  
  turismo_provincial,
  
  "resultados/tablas/turismo_provincial_integrado.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 24. DOCUMENTAR DECISIONES METODOLOGICAS
# =====================================================

notas <- c(
  
  "# Reconstruccion de la base integrada",
  
  "",
  
  "Periodo laboral: enero a diciembre de 2025.",
  
  "Fuente laboral: ENEMDU anual 2025 - INEC.",
  
  "Dominio: ocupados de 15 anios y mas.",
  
  "Variable dependiente: empleo adecuado/pleno.",
  
  "Se conservan los factores de expansion originales.",
  
  "Se conservan los estratos y las UPM.",
  
  "Educacion se incorpora como variable categorica.",
  
  "Fuente de oferta: Catastro Turistico Nacional, febrero 2025.",
  
  "Se conservan conteos originales y alternativas auditadas.",
  
  "Los identificadores de establecimientos requieren validacion final.",
  
  "Se distinguen registros ratificados y pendientes de inspeccion.",
  
  "Fuente migratoria: ESI 2025 - INEC.",
  
  "Las entradas turisticas se asignan a la jefatura migratoria.",
  
  "Las entradas no equivalen a visitas al destino provincial.",
  
  "No se imputan valores faltantes con cero.",
  
  "Las uniones son de muchos individuos a una provincia.",
  
  "La poblacion provincial oficial se incorporara posteriormente.",
  
  "El diseno muestral definitivo requiere confirmar la metodologia anual.",
  
  "Los resultados econometricos se interpretaran como asociaciones."
  
)

writeLines(
  
  notas,
  
  "documentacion/reconstruccion_base.md"
  
)

# =====================================================
# 25. VERIFICAR ARCHIVOS GENERADOS
# =====================================================

salidas <- c(
  
  "datos/procesados/base_integrada_ocupados.rds",
  
  "datos/procesados/base_integrada_diseno.rds",
  
  "datos/procesados/turismo_provincial_integrado.rds",
  
  "resultados/tablas/turismo_provincial_integrado.csv",
  
  "resultados/tablas/resumen_provincial_integrado.csv",
  
  "resultados/auditoria/identificadores_catastro.csv",
  
  "resultados/auditoria/conflictos_identificadores.csv",
  
  "documentacion/reconstruccion_base.md"
  
)

inventario_salidas <- data.frame(
  
  archivo = salidas,
  
  existe = file.exists(salidas),
  
  peso_MB = round(
    file.info(salidas)$size / 1024^2,
    3
  )
  
)

cat("\n===== ARCHIVOS GENERADOS =====\n")

print(
  inventario_salidas,
  row.names = FALSE
)

stopifnot(
  all(inventario_salidas$existe)
)

write.csv(
  inventario_salidas,
  "resultados/auditoria/salidas_script_06.csv",
  row.names = FALSE
)

# =====================================================
# 26. REGISTRAR VERSIONES DEL SOFTWARE
# =====================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo_06.txt"
)

# =====================================================
# 27. RESUMEN FINAL
# =====================================================

cat("\n========================================\n")

cat("SCRIPT 06 COMPLETADO CORRECTAMENTE\n")

cat("========================================\n")

cat(
  "Registros laborales:",
  nrow(base_integrada),
  "\n"
)

cat(
  "Registros para diseno muestral:",
  nrow(base_integrada_diseno),
  "\n"
)

cat(
  "Variables de la base laboral:",
  ncol(base_integrada),
  "\n"
)

cat(
  "Provincias:",
  n_distinct(
    base_integrada$clave_provincia
  ),
  "\n"
)

cat(
  "Estratos:",
  n_distinct(
    base_integrada_diseno$estrato
  ),
  "\n"
)

cat(
  "UPM:",
  n_distinct(
    base_integrada_diseno$upm
  ),
  "\n"
)

cat(
  "Empleo adecuado:",
  sum(base_integrada$calidad_empleo == 1),
  "\n"
)

cat(
  "Porcentaje ponderado:",
  porcentaje_integrado,
  "\n"
)

cat(
  "Entradas turisticas:",
  sum(
    turismo_provincial$entradas_turismo,
    na.rm = TRUE
  ),
  "\n"
)

cat("TRES FUENTES ORIGINALES INTEGRADAS\n")
cat("IDENTIFICADORES TURISTICOS AUDITADOS\n")
cat("DISENO MUESTRAL CONSERVADO\n")
cat("NINGUNA OBSERVACION LABORAL ELIMINADA\n")
cat("ARCHIVOS ORIGINALES SIN MODIFICACIONES\n")
cat("========================================\n")
