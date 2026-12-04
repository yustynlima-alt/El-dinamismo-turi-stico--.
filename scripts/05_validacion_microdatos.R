
# =========================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# =========================================================
# INVESTIGACION:
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =========================================================
# SCRIPT 05A: VALIDACION DE MICRODATOS ORIGINALES
# ENEMDU 2025 Y CATASTRO TURISTICO
# =========================================================


# =========================================================
# 1. CARGAR PAQUETES
# =========================================================

library(haven)
library(readxl)
library(dplyr)
library(janitor)
library(stringr)


# =========================================================
# 2. CONFIGURACION DEL PROYECTO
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
# 3. RUTAS DE LAS BASES ORIGINALES
# =========================================================

ruta_enemdu <- paste0(
  "datos/originales/ENEMDU/",
  "BDDenemdu_personas_2025_anual.sav"
)

ruta_catastro <- paste0(
  "datos/originales/MINTUR/",
  "1era-quincena-febrero-catastro-",
  "nacional-2025-banecuador.xlsx"
)

ruta_anterior <- paste0(
  "datos/procesados/",
  "base_provisional.rds"
)

archivos <- c(
  ruta_enemdu,
  ruta_catastro,
  ruta_anterior
)

cat("\n===== VERIFICACION DE ARCHIVOS =====\n")

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))


# =========================================================
# 4. SELECCIONAR VARIABLES DE LA ENEMDU
# =========================================================

variables <- c(
  "area",
  "p02",
  "p03",
  "p10a",
  "p10b",
  "nnivins",
  "condact",
  "empleo",
  "desempleo",
  "fexp",
  "estrato",
  "upm",
  "conglomerado",
  "prov",
  "id_persona",
  "id_hogar",
  "id_vivienda",
  "periodo",
  "mes"
)

metadatos <- haven::read_sav(
  ruta_enemdu,
  n_max = 0
)

nombres_originales <- names(metadatos)

nombres_limpios <- janitor::make_clean_names(
  nombres_originales
)

faltantes <- setdiff(
  variables,
  nombres_limpios
)

if (length(faltantes) > 0) {
  
  stop(
    paste(
      "Variables no encontradas:",
      paste(faltantes, collapse = ", ")
    )
  )
  
}

seleccion <- nombres_originales[
  nombres_limpios %in% variables
]


# =========================================================
# 5. IMPORTAR MICRODATOS
# =========================================================

# Solo se importan las variables necesarias.
# No se cargan las 139 variables originales.

enemdu <- haven::read_sav(
  ruta_enemdu,
  col_select = tidyselect::all_of(seleccion)
) |>
  janitor::clean_names()

cat("\n===== ENEMDU ORIGINAL 2025 =====\n")

cat(
  "Observaciones:",
  nrow(enemdu),
  "\n"
)

cat(
  "Variables importadas:",
  ncol(enemdu),
  "\n"
)

print(names(enemdu))


# =========================================================
# 6. REVISAR ETIQUETAS OFICIALES
# =========================================================

cat("\n===== ETIQUETAS OFICIALES =====\n")

revisar <- c(
  "p02",
  "p03",
  "p10a",
  "p10b",
  "nnivins",
  "area",
  "prov",
  "empleo",
  "condact"
)

for (v in revisar) {
  
  cat("\nVariable:", v, "\n")
  
  print(
    attr(enemdu[[v]], "label")
  )
  
  print(
    attr(enemdu[[v]], "labels")
  )
  
}

# Guardar diccionario de variables

diccionario <- data.frame(
  
  variable = names(enemdu),
  
  descripcion = vapply(
    enemdu,
    function(x) {
      
      etiqueta <- attr(x, "label")
      
      if (is.null(etiqueta)) {
        return("")
      }
      
      as.character(etiqueta)[1]
      
    },
    character(1)
  )
)

write.csv(
  diccionario,
  "resultados/auditoria/diccionario_microdatos.csv",
  row.names = FALSE
)


# =========================================================
# 7. VALIDAR PERIODOS
# =========================================================

cat("\n===== PERIODOS DE LA ENEMDU =====\n")

print(table(
  enemdu$periodo,
  useNA = "always"
))

cat("\n===== MESES DE LA ENEMDU =====\n")

print(table(
  enemdu$mes,
  useNA = "always"
))


# =========================================================
# 8. CONDICION DE ACTIVIDAD
# =========================================================

cat("\n===== CONDICION DE ACTIVIDAD =====\n")

enemdu <- enemdu |>
  mutate(
    condact_num = as.numeric(condact)
  )

print(table(
  enemdu$condact_num,
  useNA = "always"
))

cat("\n===== VARIABLE EMPLEO =====\n")

print(table(
  enemdu$empleo,
  useNA = "always"
))

cat("\n===== CONDICION DE ACTIVIDAD Y EMPLEO =====\n")

print(table(
  enemdu$condact_num,
  enemdu$empleo,
  useNA = "ifany"
))


# =========================================================
# 9. VALIDAR EDAD
# =========================================================

cat("\n===== VARIABLE EDAD =====\n")

print(
  attr(enemdu$p03, "label")
)

print(
  summary(enemdu$p03)
)


# =========================================================
# 10. PRIMERA DEFINICION DE EMPLEO
# =========================================================

# Incluye empleo no clasificado: condact de 1 a 6.

ocupados_a <- enemdu |>
  filter(
    p03 >= 15,
    condact_num %in% 1:6
  ) |>
  mutate(
    calidad_empleo = as.integer(
      condact_num == 1
    )
  )


# =========================================================
# 11. SEGUNDA DEFINICION DE EMPLEO
# =========================================================

# Excluye empleo no clasificado: condact de 1 a 5.

ocupados_b <- enemdu |>
  filter(
    p03 >= 15,
    condact_num %in% 1:5
  ) |>
  mutate(
    calidad_empleo = as.integer(
      condact_num == 1
    )
  )


# =========================================================
# 12. REPRODUCIR EXACTAMENTE EL FILTRO ORIGINAL
# =========================================================

# Este filtro corresponde al codigo original
# Base de datos.R que recuperamos anteriormente.

ocupados_original <- enemdu |>
  filter(
    p03 >= 15,
    !is.na(condact),
    empleo == 1
  ) |>
  mutate(
    
    calidad_empleo = as.integer(
      condact == 1
    ),
    
    mujer = as.integer(
      p02 == 2
    ),
    
    edad = as.numeric(p03),
    
    urbano = as.integer(
      area == 1
    ),
    
    educacion = as.numeric(
      nnivins
    ),
    
    provincia = as.character(
      haven::as_factor(prov)
    )
    
  )

cat("\n===== FILTRO LABORAL ORIGINAL =====\n")

cat(
  "Observaciones:",
  nrow(ocupados_original),
  "\n"
)

print(table(
  ocupados_original$condact_num,
  useNA = "always"
))

print(table(
  ocupados_original$calidad_empleo,
  useNA = "always"
))


# =========================================================
# 13. VALIDAR FACTORES DE EXPANSION
# =========================================================

validar_pesos <- function(base) {
  
  stopifnot(
    is.numeric(base$fexp),
    all(is.finite(base$fexp)),
    all(base$fexp > 0)
  )
  
}

validar_pesos(ocupados_a)

validar_pesos(ocupados_b)

validar_pesos(ocupados_original)

cat("\n===== FACTORES DE EXPANSION =====\n")

print(
  summary(ocupados_original$fexp)
)

cat(
  "Suma de factores:",
  sum(ocupados_original$fexp),
  "\n"
)


# =========================================================
# 14. FUNCION PARA COMPARAR DEFINICIONES
# =========================================================

resumir <- function(base, nombre) {
  
  data.frame(
    
    definicion = nombre,
    
    observaciones = nrow(base),
    
    empleo_adecuado = sum(
      base$calidad_empleo == 1
    ),
    
    otros_empleos = sum(
      base$calidad_empleo == 0
    ),
    
    porcentaje_sin_ponderar = mean(
      base$calidad_empleo
    ) * 100,
    
    porcentaje_ponderado = weighted.mean(
      base$calidad_empleo,
      base$fexp
    ) * 100,
    
    suma_factores = sum(base$fexp)
    
  )
  
}


# =========================================================
# 15. IMPORTAR BASE ANTERIOR
# =========================================================

base_anterior <- readRDS(
  ruta_anterior
)

referencia <- resumir(
  base_anterior,
  "Base anterior"
)


# =========================================================
# 16. COMPARAR LAS DEFINICIONES DE EMPLEO
# =========================================================

comparacion <- bind_rows(
  
  resumir(
    ocupados_a,
    "Condact 1 a 6"
  ),
  
  resumir(
    ocupados_b,
    "Condact 1 a 5"
  ),
  
  resumir(
    ocupados_original,
    "Filtro original empleo igual a 1"
  ),
  
  referencia
  
)

cat("\n===== COMPARACION DE DEFINICIONES =====\n")

print(
  comparacion,
  row.names = FALSE
)

write.csv(
  comparacion,
  "resultados/auditoria/comparacion_definicion_empleo.csv",
  row.names = FALSE
)

comparacion_original <- bind_rows(
  
  resumir(
    ocupados_original,
    "Filtro original"
  ),
  
  referencia
  
)

write.csv(
  comparacion_original,
  "resultados/auditoria/reproduccion_laboral.csv",
  row.names = FALSE
)


# =========================================================
# 17. COMPROBAR REPRODUCCION DE RESULTADOS
# =========================================================

cat("\n===== VALIDACION DE REPRODUCCION =====\n")

n_nuevo <- nrow(ocupados_original)

n_anterior <- nrow(base_anterior)

p_nuevo <- weighted.mean(
  ocupados_original$calidad_empleo,
  ocupados_original$fexp
)

p_anterior <- weighted.mean(
  base_anterior$calidad_empleo,
  base_anterior$fexp
)

cat(
  "Observaciones reconstruidas:",
  n_nuevo,
  "\n"
)

cat(
  "Observaciones anteriores:",
  n_anterior,
  "\n"
)

cat(
  "Diferencia de observaciones:",
  n_nuevo - n_anterior,
  "\n"
)

cat(
  "Porcentaje ponderado reconstruido:",
  p_nuevo * 100,
  "\n"
)

cat(
  "Porcentaje ponderado anterior:",
  p_anterior * 100,
  "\n"
)

cat(
  "Diferencia en puntos porcentuales:",
  (p_nuevo - p_anterior) * 100,
  "\n"
)

if (
  n_nuevo == n_anterior &&
  abs(p_nuevo - p_anterior) < 0.000001
) {
  
  cat(
    "\nCOINCIDENCIA DE TAMAÑO Y MEDIA PONDERADA\n"
  )
  
} else {
  
  warning(
    "Existen diferencias con la base anterior."
  )
  
}


# =========================================================
# 18. HOMOLOGAR NOMBRES PROVINCIALES
# =========================================================

limpiar_provincia <- function(x) {
  
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower(locale = "es") |>
    stringi::stri_trans_general("Latin-ASCII")
  
}

ocupados_original <- ocupados_original |>
  mutate(
    clave_provincia = limpiar_provincia(
      provincia
    )
  )

provincias_referencia <- base_anterior |>
  distinct(provincia) |>
  mutate(
    clave_provincia = limpiar_provincia(
      provincia
    )
  )

stopifnot(
  !anyDuplicated(
    provincias_referencia$clave_provincia
  )
)

cat("\n===== PROVINCIAS EN LA ENEMDU =====\n")

print(
  ocupados_original |>
    count(provincia),
  n = Inf
)

cat("\n===== PROVINCIAS SIN CORRESPONDENCIA =====\n")

print(
  ocupados_original |>
    distinct(clave_provincia) |>
    anti_join(
      provincias_referencia,
      by = "clave_provincia"
    )
)


# =========================================================
# 19. COMPARAR RESULTADOS POR PROVINCIA
# =========================================================

prov_nueva <- ocupados_original |>
  group_by(clave_provincia) |>
  summarise(
    
    n_reconstruido = n(),
    
    adecuados_reconstruidos = sum(
      calidad_empleo == 1
    ),
    
    ponderado_reconstruido = weighted.mean(
      calidad_empleo,
      fexp
    ) * 100,
    
    .groups = "drop"
    
  )

prov_anterior <- base_anterior |>
  mutate(
    clave_provincia = limpiar_provincia(
      provincia
    )
  ) |>
  group_by(clave_provincia) |>
  summarise(
    
    n_anterior = n(),
    
    adecuados_anteriores = sum(
      calidad_empleo == 1
    ),
    
    ponderado_anterior = weighted.mean(
      calidad_empleo,
      fexp
    ) * 100,
    
    .groups = "drop"
    
  )

comparacion_provincial <- provincias_referencia |>
  full_join(
    prov_nueva,
    by = "clave_provincia",
    relationship = "one-to-one"
  ) |>
  full_join(
    prov_anterior,
    by = "clave_provincia",
    relationship = "one-to-one"
  ) |>
  mutate(
    
    diferencia_n =
      n_reconstruido - n_anterior,
    
    diferencia_adecuados =
      adecuados_reconstruidos -
      adecuados_anteriores,
    
    diferencia_ponderada =
      ponderado_reconstruido -
      ponderado_anterior
    
  )

cat("\n===== COMPARACION PROVINCIAL =====\n")

print(
  comparacion_provincial,
  n = Inf,
  width = Inf
)

write.csv(
  comparacion_provincial,
  "resultados/auditoria/reproduccion_provincial.csv",
  row.names = FALSE
)


# =========================================================
# 20. VALIDAR VARIABLES RECONSTRUIDAS
# =========================================================

variables_validar <- c(
  "calidad_empleo",
  "provincia",
  "mujer",
  "edad",
  "urbano",
  "educacion",
  "fexp",
  "estrato",
  "upm",
  "conglomerado",
  "id_persona",
  "id_hogar",
  "id_vivienda",
  "periodo",
  "mes"
)

revision <- data.frame(
  
  variable = variables_validar,
  
  faltantes = sapply(
    ocupados_original[variables_validar],
    function(x) sum(is.na(x))
  ),
  
  valores_distintos = sapply(
    ocupados_original[variables_validar],
    function(x) {
      n_distinct(x, na.rm = TRUE)
    }
  )
  
)

cat("\n===== VARIABLES RECONSTRUIDAS =====\n")

print(
  revision,
  row.names = FALSE
)

write.csv(
  revision,
  "resultados/auditoria/variables_reconstruidas.csv",
  row.names = FALSE
)


# =========================================================
# 21. VALIDAR DISENO MUESTRAL
# =========================================================

variables_diseno <- c(
  "estrato",
  "upm",
  "conglomerado",
  "fexp"
)

revision_diseno <- data.frame(
  
  variable = variables_diseno,
  
  faltantes_base_total = sapply(
    enemdu[variables_diseno],
    function(x) sum(is.na(x))
  ),
  
  faltantes_ocupados = sapply(
    ocupados_original[variables_diseno],
    function(x) sum(is.na(x))
  ),
  
  valores_distintos = sapply(
    enemdu[variables_diseno],
    function(x) {
      n_distinct(x, na.rm = TRUE)
    }
  )
  
)

cat("\n===== DISENO MUESTRAL =====\n")

print(
  revision_diseno,
  row.names = FALSE
)

write.csv(
  revision_diseno,
  "resultados/auditoria/revision_diseno_muestral.csv",
  row.names = FALSE
)

cat(
  "Pesos invalidos en la base total:",
  sum(
    !is.finite(enemdu$fexp) |
      enemdu$fexp <= 0
  ),
  "\n"
)


# =========================================================
# 22. UNIDADES PRIMARIAS POR ESTRATO
# =========================================================

upm_estrato <- enemdu |>
  filter(
    !is.na(estrato),
    !is.na(upm)
  ) |>
  group_by(estrato) |>
  summarise(
    
    unidades = n_distinct(upm),
    
    observaciones = n(),
    
    .groups = "drop"
    
  )

cat("\n===== UPM POR ESTRATO =====\n")

print(
  summary(upm_estrato$unidades)
)

cat(
  "Numero de estratos:",
  nrow(upm_estrato),
  "\n"
)

cat(
  "Estratos con una sola UPM:",
  sum(upm_estrato$unidades == 1),
  "\n"
)

write.csv(
  upm_estrato,
  "resultados/auditoria/upm_por_estrato.csv",
  row.names = FALSE
)

# Revisar si una UPM aparece en diferentes estratos

revision_upm <- enemdu |>
  filter(
    !is.na(estrato),
    !is.na(upm)
  ) |>
  distinct(upm, estrato) |>
  count(
    upm,
    name = "numero_estratos"
  )

cat(
  "UPM presentes en mas de un estrato:",
  sum(revision_upm$numero_estratos > 1),
  "\n"
)


# =========================================================
# 23. VALIDAR IDENTIFICADORES INDIVIDUALES
# =========================================================

cat("\n===== IDENTIFICADORES =====\n")

cat(
  "Identificadores individuales distintos:",
  n_distinct(
    enemdu$id_persona,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Identificadores faltantes:",
  sum(is.na(enemdu$id_persona)),
  "\n"
)

cat(
  "Identificadores repetidos no faltantes:",
  sum(duplicated(
    na.omit(enemdu$id_persona)
  )),
  "\n"
)

cat(
  "Repeticiones de persona, periodo y mes:",
  sum(duplicated(
    enemdu[
      c(
        "id_persona",
        "periodo",
        "mes"
      )
    ]
  )),
  "\n"
)

# No eliminar registros automaticamente.
# La ENEMDU puede contener observaciones
# repetidas de una persona en distintos meses.


# =========================================================
# 24. GUARDAR BASE LABORAL RECONSTRUIDA
# =========================================================

base_laboral <- ocupados_original |>
  select(
    calidad_empleo,
    provincia,
    clave_provincia,
    mujer,
    edad,
    urbano,
    educacion,
    fexp,
    estrato,
    upm,
    conglomerado,
    id_persona,
    id_hogar,
    id_vivienda,
    periodo,
    mes,
    condact,
    empleo
  )

saveRDS(
  base_laboral,
  "datos/procesados/base_laboral_reconstruida.rds"
)

cat("\n===== BASE LABORAL GUARDADA =====\n")

cat(
  "Observaciones:",
  nrow(base_laboral),
  "\n"
)

cat(
  "Variables:",
  ncol(base_laboral),
  "\n"
)


# =========================================================
# 25. CONSERVAR BASE COMPLETA PARA DISENO MUESTRAL
# =========================================================

# Se conserva el universo original de personas.
# Esto permitira construir el diseno muestral
# antes de seleccionar el dominio de ocupados.

base_diseno <- enemdu |>
  mutate(
    
    dominio_ocupados =
      !is.na(p03) &
      p03 >= 15 &
      !is.na(condact) &
      empleo %in% 1,
    
    calidad_empleo = if_else(
      dominio_ocupados,
      as.integer(condact_num == 1),
      NA_integer_
    ),
    
    mujer = as.integer(p02 == 2),
    
    edad = as.numeric(p03),
    
    urbano = as.integer(area == 1),
    
    educacion = as.numeric(nnivins),
    
    provincia = as.character(
      haven::as_factor(prov)
    ),
    
    clave_provincia = limpiar_provincia(
      provincia
    )
    
  ) |>
  select(
    dominio_ocupados,
    calidad_empleo,
    provincia,
    clave_provincia,
    mujer,
    edad,
    urbano,
    educacion,
    fexp,
    estrato,
    upm,
    conglomerado,
    id_persona,
    id_hogar,
    id_vivienda,
    periodo,
    mes,
    condact,
    empleo
  )

stopifnot(
  sum(base_diseno$dominio_ocupados) ==
    nrow(base_laboral)
)

saveRDS(
  base_diseno,
  "datos/procesados/base_diseno_completa.rds"
)

cat("\n===== BASE PARA DISENO MUESTRAL =====\n")

cat(
  "Registros totales:",
  nrow(base_diseno),
  "\n"
)

cat(
  "Registros del dominio de ocupados:",
  sum(base_diseno$dominio_ocupados),
  "\n"
)

# Todavia no se estima el diseno definitivo.
# Primero debe revisarse la metodologia anual.


# =========================================================
# 26. IMPORTAR CATASTRO TURISTICO
# =========================================================

cat("\n===== CATASTRO TURISTICO =====\n")

cabecera <- read_excel(
  ruta_catastro,
  sheet = "Hoja1",
  n_max = 0
)

nombres_catastro <- make_clean_names(
  names(cabecera)
)

variables_catastro <- c(
  "codigo_de_establecimiento_ruc",
  "numero_de_registro",
  "provincia",
  "actividad_modalidad",
  "clasificacion",
  "estado_registro_del_establecimiento"
)

stopifnot(
  all(
    variables_catastro %in%
      nombres_catastro
  )
)

tipos <- ifelse(
  nombres_catastro %in%
    variables_catastro,
  "text",
  "skip"
)

catastro <- read_excel(
  ruta_catastro,
  sheet = "Hoja1",
  col_types = tipos
) |>
  clean_names()

cat(
  "Registros del catastro:",
  nrow(catastro),
  "\n"
)

print(names(catastro))


# =========================================================
# 27. ESTADOS DE LOS ESTABLECIMIENTOS
# =========================================================

cat("\n===== ESTADOS DE REGISTRO =====\n")

estados <- catastro |>
  count(
    estado_registro_del_establecimiento,
    sort = TRUE
  )

print(estados, n = Inf)

write.csv(
  estados,
  "resultados/auditoria/estados_catastro.csv",
  row.names = FALSE
)


# =========================================================
# 28. ACTIVIDADES TURISTICAS
# =========================================================

cat("\n===== ACTIVIDADES TURISTICAS =====\n")

actividades <- catastro |>
  count(
    actividad_modalidad,
    sort = TRUE
  )

print(actividades, n = Inf)

write.csv(
  actividades,
  "resultados/auditoria/actividades_catastro.csv",
  row.names = FALSE
)


# =========================================================
# 29. ACTIVIDADES SEGUN ESTADO DE REGISTRO
# =========================================================

actividad_estado <- catastro |>
  count(
    actividad_modalidad,
    estado_registro_del_establecimiento,
    sort = TRUE
  )

cat("\n===== ACTIVIDADES SEGUN ESTADO =====\n")

print(
  actividad_estado,
  n = Inf
)

write.csv(
  actividad_estado,
  "resultados/auditoria/actividad_estado_catastro.csv",
  row.names = FALSE
)


# =========================================================
# 30. VALIDAR IDENTIFICACION DE ESTABLECIMIENTOS
# =========================================================

cat("\n===== IDENTIFICACION DE ESTABLECIMIENTOS =====\n")

codigos_validos <- catastro |>
  filter(
    !is.na(codigo_de_establecimiento_ruc),
    trimws(codigo_de_establecimiento_ruc) != ""
  )

cat(
  "Registros totales:",
  nrow(catastro),
  "\n"
)

cat(
  "Codigos distintos:",
  n_distinct(
    codigos_validos$codigo_de_establecimiento_ruc
  ),
  "\n"
)

cat(
  "Codigos faltantes o vacios:",
  nrow(catastro) - nrow(codigos_validos),
  "\n"
)

cat(
  "Codigos repetidos:",
  sum(duplicated(
    codigos_validos$codigo_de_establecimiento_ruc
  )),
  "\n"
)

cat(
  "Numeros de registro distintos:",
  n_distinct(
    catastro$numero_de_registro,
    na.rm = TRUE
  ),
  "\n"
)

# Revisar establecimientos con varias actividades

establecimientos_revision <- codigos_validos |>
  group_by(
    codigo_de_establecimiento_ruc
  ) |>
  summarise(
    
    registros = n(),
    
    actividades_distintas = n_distinct(
      actividad_modalidad,
      na.rm = TRUE
    ),
    
    provincias_distintas = n_distinct(
      limpiar_provincia(provincia),
      na.rm = TRUE
    ),
    
    .groups = "drop"
    
  )

cat(
  "Codigos con varias actividades:",
  sum(
    establecimientos_revision$actividades_distintas > 1
  ),
  "\n"
)

cat(
  "Codigos presentes en varias provincias:",
  sum(
    establecimientos_revision$provincias_distintas > 1
  ),
  "\n"
)

# No se eliminan codigos repetidos automaticamente.
# Debe verificarse si representan varias actividades.


# =========================================================
# 31. COBERTURA PROVINCIAL DEL CATASTRO
# =========================================================

catastro <- catastro |>
  mutate(
    clave_provincia = limpiar_provincia(
      provincia
    )
  )

cobertura_catastro <- catastro |>
  group_by(clave_provincia) |>
  summarise(
    
    registros = n(),
    
    establecimientos_distintos = n_distinct(
      
      codigo_de_establecimiento_ruc[
        !is.na(codigo_de_establecimiento_ruc) &
          trimws(codigo_de_establecimiento_ruc) != ""
      ],
      
      na.rm = TRUE
      
    ),
    
    .groups = "drop"
    
  )

cat("\n===== COBERTURA PROVINCIAL DEL CATASTRO =====\n")

print(
  cobertura_catastro,
  n = Inf
)

write.csv(
  cobertura_catastro,
  "resultados/auditoria/cobertura_catastro.csv",
  row.names = FALSE
)


# =========================================================
# 32. RECONSTRUIR OFERTA TURISTICA ORIGINAL
# =========================================================

# Se reproduce el criterio original:
# contar filas del catastro por provincia.
# Aun no se aplican filtros de estado de registro.

oferta_reconstruida <- catastro |>
  group_by(clave_provincia) |>
  summarise(
    
    establecimientos_reconstruidos = n(),
    
    alojamiento_reconstruido = sum(
      actividad_modalidad == "ALOJAMIENTO",
      na.rm = TRUE
    ),
    
    .groups = "drop"
    
  )

cat("\n===== OFERTA TURISTICA RECONSTRUIDA =====\n")

print(
  oferta_reconstruida,
  n = Inf
)


# =========================================================
# 33. COMPARAR OFERTA CON LA BASE ANTERIOR
# =========================================================

oferta_anterior <- base_anterior |>
  distinct(
    provincia,
    establecimientos,
    alojamiento
  ) |>
  mutate(
    clave_provincia = limpiar_provincia(
      provincia
    )
  )

stopifnot(
  !anyDuplicated(
    oferta_anterior$clave_provincia
  )
)

comparacion_oferta <- oferta_anterior |>
  full_join(
    oferta_reconstruida,
    by = "clave_provincia",
    relationship = "one-to-one"
  ) |>
  mutate(
    
    diferencia_establecimientos =
      establecimientos_reconstruidos -
      establecimientos,
    
    diferencia_alojamiento =
      alojamiento_reconstruido -
      alojamiento
    
  )

cat("\n===== COMPARACION DE OFERTA TURISTICA =====\n")

print(
  comparacion_oferta,
  n = Inf,
  width = Inf
)

write.csv(
  comparacion_oferta,
  "resultados/auditoria/comparacion_oferta_turistica.csv",
  row.names = FALSE
)

cat(
  "Provincias con conteos coincidentes:",
  sum(
    comparacion_oferta$diferencia_establecimientos == 0 &
      comparacion_oferta$diferencia_alojamiento == 0,
    na.rm = TRUE
  ),
  "\n"
)


# =========================================================
# 34. GUARDAR OFERTA TURISTICA PROVISIONAL
# =========================================================

oferta_provincial <- provincias_referencia |>
  left_join(
    oferta_reconstruida,
    by = "clave_provincia",
    relationship = "one-to-one"
  ) |>
  rename(
    
    establecimientos =
      establecimientos_reconstruidos,
    
    alojamiento =
      alojamiento_reconstruido
    
  )

stopifnot(
  nrow(oferta_provincial) == 24,
  !anyDuplicated(
    oferta_provincial$clave_provincia
  )
)

if (
  anyNA(oferta_provincial$establecimientos) ||
  anyNA(oferta_provincial$alojamiento)
) {
  
  warning(
    "Existen provincias sin correspondencia en el catastro."
  )
  
}

saveRDS(
  oferta_provincial,
  "datos/procesados/oferta_turistica_reconstruida.rds"
)

write.csv(
  oferta_provincial,
  "resultados/tablas/oferta_turistica_reconstruida.csv",
  row.names = FALSE
)


# =========================================================
# 35. INVENTARIO DE ARCHIVOS ORIGINALES
# =========================================================

fuentes <- data.frame(
  
  fuente = c(
    "ENEMDU anual 2025",
    "Catastro turistico",
    "Base provisional anterior"
  ),
  
  archivo = archivos,
  
  peso_MB = round(
    file.info(archivos)$size / 1024^2,
    3
  ),
  
  md5 = unname(
    tools::md5sum(archivos)
  )
  
)

write.csv(
  fuentes,
  "resultados/auditoria/fuentes_validacion_05a.csv",
  row.names = FALSE
)

print(
  fuentes,
  row.names = FALSE
)


# =========================================================
# 36. COMPROBAR ARCHIVOS GENERADOS
# =========================================================

archivos_generados <- c(
  
  "datos/procesados/base_laboral_reconstruida.rds",
  
  "datos/procesados/base_diseno_completa.rds",
  
  "datos/procesados/oferta_turistica_reconstruida.rds",
  
  "resultados/auditoria/comparacion_definicion_empleo.csv",
  
  "resultados/auditoria/reproduccion_laboral.csv",
  
  "resultados/auditoria/reproduccion_provincial.csv",
  
  "resultados/auditoria/revision_diseno_muestral.csv",
  
  "resultados/auditoria/comparacion_oferta_turistica.csv"
  
)

cat("\n===== ARCHIVOS GENERADOS =====\n")

print(data.frame(
  archivo = archivos_generados,
  existe = file.exists(archivos_generados)
))

stopifnot(
  all(file.exists(archivos_generados))
)


# =========================================================
# 37. REGISTRAR VERSIONES DEL SOFTWARE
# =========================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo_05.txt"
)


# =========================================================
# 38. RESUMEN FINAL
# =========================================================

cat("\n========================================\n")

cat("SCRIPT 05A COMPLETADO CORRECTAMENTE\n")

cat("========================================\n")

cat(
  "Observaciones originales ENEMDU:",
  nrow(enemdu),
  "\n"
)

cat(
  "Observaciones laborales reconstruidas:",
  nrow(base_laboral),
  "\n"
)

cat(
  "Registros con empleo adecuado:",
  sum(base_laboral$calidad_empleo == 1),
  "\n"
)

cat(
  "Porcentaje ponderado:",
  weighted.mean(
    base_laboral$calidad_empleo,
    base_laboral$fexp
  ) * 100,
  "\n"
)

cat(
  "Provincias laborales:",
  n_distinct(
    base_laboral$clave_provincia,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Estratos:",
  n_distinct(
    base_diseno$estrato,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "UPM distintas:",
  n_distinct(
    base_diseno$upm,
    na.rm = TRUE
  ),
  "\n"
)

cat(
  "Registros del catastro:",
  nrow(catastro),
  "\n"
)

cat("BASE LABORAL RECONSTRUIDA\n")
cat("BASE PARA DISENO MUESTRAL GUARDADA\n")
cat("CATASTRO TURISTICO AUDITADO\n")
cat("OFERTA TURISTICA RECONSTRUIDA\n")
cat("ARCHIVOS ORIGINALES SIN MODIFICACIONES\n")
cat("========================================\n")
