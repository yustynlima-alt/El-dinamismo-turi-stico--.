# Conversion de codigos CONDACT: preserva los valores SPSS, no sus etiquetas.
codigo_condact_99d <- function (x) 
{
    if (is.factor(x)) 
        x <- as.character(x)
    if (inherits(x, "vctrs_vctr")) 
        x <- vctrs::vec_data(x)
    stopifnot(is.numeric(x) || is.character(x))
    z <- suppressWarnings(as.numeric(trimws(as.character(x))))
    stopifnot(all(is.na(x) | !is.na(z)))
    z
}


# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# =====================================================
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# SCRIPT 08: CONFIGURACION DEL DISENO MUESTRAL
# ENEMDU ANUAL 2025
# =====================================================

library(dplyr)
library(survey)

# =====================================================
# 1. CONFIGURACION
# =====================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "datos/procesados",
  "resultados/auditoria",
  "resultados/tablas",
  "resultados/modelos",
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
# 2. VERIFICAR BASES
# =====================================================

archivos <- c(
  "datos/procesados/base_modelos_diseno.rds",
  "datos/procesados/base_modelos_ocupados.rds",
  "datos/procesados/turismo_indice_provincial.rds"
)

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =====================================================
# 3. IMPORTAR BASES
# =====================================================

base_completa <- readRDS(archivos[1])

base_ocupados <- readRDS(archivos[2])

turismo <- readRDS(archivos[3])

stopifnot(
  nrow(base_completa) == 334786,
  nrow(base_ocupados) == 161906,
  nrow(turismo) == 24
)

# =====================================================
# 4. VALIDAR VARIABLES REQUERIDAS
# =====================================================

variables <- c(
  "dominio_ocupados",
  "calidad_empleo",
  "provincia",
  "clave_provincia",
  "mujer",
  "edad",
  "urbano",
  "educacion",
  "educacion_factor",
  "fexp",
  "estrato",
  "upm",
  "conglomerado",
  "id_persona",
  "periodo",
  "mes",
  "condact",
  "indice_turistico",
  "nivel_turistico",
  "intensidad_turistica"
)

faltantes <- setdiff(
  variables,
  names(base_completa)
)

if (length(faltantes) > 0) {
  stop(
    paste(
      "Variables no encontradas:",
      paste(faltantes, collapse = ", ")
    )
  )
}

# =====================================================
# 5. VALIDAR PESOS E IDENTIFICADORES
# =====================================================

stopifnot(
  !anyNA(base_completa$fexp),
  !anyNA(base_completa$estrato),
  !anyNA(base_completa$upm),
  !anyNA(base_completa$id_persona),
  !anyNA(base_completa$dominio_ocupados),
  all(is.finite(base_completa$fexp)),
  all(base_completa$fexp > 0),
  !anyDuplicated(base_completa$id_persona)
)

cat("\n===== FACTORES DE EXPANSION =====\n")

print(summary(base_completa$fexp))

cat(
  "Suma de factores de la base completa:",
  sum(base_completa$fexp),
  "\n"
)

# No dividir los factores entre 12.
# Se utilizan los pesos anuales originales.

# =====================================================
# 6. AUDITAR ESTRATOS
# =====================================================

estratos_revision <- base_completa |>
  group_by(estrato) |>
  summarise(
    observaciones = n(),
    
    unidades = n_distinct(upm),
    
    provincias = n_distinct(
      clave_provincia,
      na.rm = TRUE
    ),
    
    areas = n_distinct(
      urbano,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

cat("\n===== AUDITORIA DE ESTRATOS =====\n")

cat(
  "Estratos distintos:",
  nrow(estratos_revision),
  "\n"
)

cat(
  "Estratos con una sola UPM:",
  sum(estratos_revision$unidades == 1),
  "\n"
)

cat(
  "Estratos con varias provincias:",
  sum(estratos_revision$provincias > 1),
  "\n"
)

cat(
  "Estratos con varias areas:",
  sum(estratos_revision$areas > 1),
  "\n"
)

print(summary(estratos_revision$unidades))

write.csv(
  estratos_revision,
  "resultados/auditoria/auditoria_estratos_08.csv",
  row.names = FALSE
)

# =====================================================
# 7. VALIDAR UPM
# =====================================================

upm_revision <- base_completa |>
  group_by(upm) |>
  summarise(
    estratos = n_distinct(estrato),
    
    provincias = n_distinct(
      clave_provincia,
      na.rm = TRUE
    ),
    
    areas = n_distinct(
      urbano,
      na.rm = TRUE
    ),
    
    meses = n_distinct(mes),
    
    observaciones = n(),
    
    .groups = "drop"
  )

cat("\n===== AUDITORIA DE UPM =====\n")

cat(
  "UPM distintas:",
  nrow(upm_revision),
  "\n"
)

cat(
  "UPM en varios estratos:",
  sum(upm_revision$estratos > 1),
  "\n"
)

cat(
  "UPM en varias provincias:",
  sum(upm_revision$provincias > 1),
  "\n"
)

cat(
  "UPM presentes en varios meses:",
  sum(upm_revision$meses > 1),
  "\n"
)

stopifnot(
  all(upm_revision$estratos == 1),
  all(estratos_revision$unidades >= 2)
)

if (
  any(estratos_revision$provincias > 1) ||
  any(estratos_revision$areas > 1) ||
  any(upm_revision$provincias > 1) ||
  any(upm_revision$areas > 1)
) {
  warning(
    "Revisar la composicion geografica del diseno."
  )
}

# Guardar solamente resultados agregados.

resumen_upm <- data.frame(
  upm_totales = nrow(upm_revision),
  
  upm_varios_estratos =
    sum(upm_revision$estratos > 1),
  
  upm_varias_provincias =
    sum(upm_revision$provincias > 1),
  
  upm_varias_areas =
    sum(upm_revision$areas > 1),
  
  upm_varios_meses =
    sum(upm_revision$meses > 1)
)

write.csv(
  resumen_upm,
  "resultados/auditoria/resumen_upm_08.csv",
  row.names = FALSE
)

# =====================================================
# 8. AUDITAR COBERTURA PROVINCIAL
# =====================================================

cobertura <- base_completa |>
  group_by(clave_provincia) |>
  summarise(
    observaciones = n(),
    
    ocupados = sum(dominio_ocupados),
    
    estratos = n_distinct(estrato),
    
    upm = n_distinct(upm),
    
    .groups = "drop"
  )

cat("\n===== COBERTURA MUESTRAL =====\n")

print(cobertura, n = Inf)

write.csv(
  cobertura,
  "resultados/auditoria/cobertura_muestral_08.csv",
  row.names = FALSE
)

# =====================================================
# 9. PREPARAR BASE PARA EL DISENO
# =====================================================

base_completa <- base_completa |>
  mutate(
    fexp = as.numeric(fexp),
    
    estrato = as.character(estrato),
    
    upm = as.character(upm),
    
    calidad_empleo = as.integer(
      calidad_empleo
    ),
    
    mes_factor = factor(mes),
    
    edad_cuadrado = edad^2,
    
    educacion_factor = factor(
      educacion,
      levels = 1:5,
      labels = c(
        "Ninguno",
        "Centro de alfabetizacion",
        "Educacion basica",
        "Educacion media/bachillerato",
        "Superior"
      )
    ),
    
    dominio_clasificados =
      dominio_ocupados &
      codigo_condact_99d(condact) %in% 1:5
  )

# =====================================================
# 10. CONFIGURAR TRATAMIENTO DE ESTRATOS
# =====================================================

# La auditoria anterior no encontro estratos
# con una sola UPM en la base completa.
# No se aplican correcciones arbitrarias.

options(
  survey.lonely.psu = "fail"
)

# =====================================================
# 11. DECLARAR DISENO MUESTRAL
# =====================================================

# Fuente:
# INEC, Diseno Muestral ENEMDU Anual 2025.
# Pagina 39, tabla 11.
#
# Se utiliza la aproximacion mediante UPM,
# estratificacion y pesos calibrados.

diseno_completo <- survey::svydesign(
  ids = ~upm,
  
  strata = ~estrato,
  
  weights = ~fexp,
  
  data = base_completa,
  
  nest = TRUE
)

cat("\n===== DISENO MUESTRAL COMPLETO =====\n")

print(diseno_completo)

cat(
  "Grados de libertad:",
  survey::degf(diseno_completo),
  "\n"
)

# =====================================================
# 12. SELECCIONAR DOMINIO DE OCUPADOS
# =====================================================

# Primero se declara el diseno completo.
# Luego se selecciona la subpoblacion.

diseno_ocupados <- subset(
  diseno_completo,
  dominio_ocupados
)

cat("\n===== DISENO DEL DOMINIO LABORAL =====\n")

print(diseno_ocupados)

stopifnot(
  nrow(diseno_ocupados$variables) == 161906
)

cat(
  "Grados de libertad del dominio:",
  survey::degf(diseno_ocupados),
  "\n"
)

# =====================================================
# 13. VALIDAR VARIABLES DEL MODELO
# =====================================================

variables_modelo <- c(
  "calidad_empleo",
  "indice_turistico",
  "edad",
  "edad_cuadrado",
  "mujer",
  "urbano",
  "educacion_factor",
  "fexp",
  "clave_provincia"
)

revision <- data.frame(
  variable = variables_modelo,
  
  faltantes = sapply(
    diseno_ocupados$variables[
      variables_modelo
    ],
    function(x) sum(is.na(x))
  )
)

cat("\n===== VALIDACION DE VARIABLES =====\n")

print(revision, row.names = FALSE)

stopifnot(all(revision$faltantes == 0))

write.csv(
  revision,
  "resultados/auditoria/variables_modelo_08.csv",
  row.names = FALSE
)

# =====================================================
# 14. EMPLEO ADECUADO NACIONAL
# =====================================================

media_nacional <- survey::svymean(
  ~calidad_empleo,
  design = diseno_ocupados,
  na.rm = TRUE
)

print(media_nacional)

# Intervalo de confianza al 95%.
# Se utilizan los grados de libertad del diseno.

ic_nacional <- confint(
  media_nacional,
  level = 0.95,
  df = survey::degf(diseno_ocupados)
)

resultado_nacional <- data.frame(
  indicador =
    "Empleo adecuado entre ocupados",
  
  observaciones =
    nrow(diseno_ocupados$variables),
  
  porcentaje =
    as.numeric(coef(media_nacional)) * 100,
  
  error_estandar_pp =
    as.numeric(survey::SE(media_nacional)) * 100,
  
  limite_inferior =
    as.numeric(ic_nacional[1, 1]) * 100,
  
  limite_superior =
    as.numeric(ic_nacional[1, 2]) * 100
)

cat("\n===== EMPLEO ADECUADO NACIONAL =====\n")

print(resultado_nacional, row.names = FALSE)

stopifnot(
  abs(
    resultado_nacional$porcentaje -
      38.50451
  ) < 0.00001
)

write.csv(
  resultado_nacional,
  "resultados/tablas/empleo_nacional_diseno.csv",
  row.names = FALSE
)

# =====================================================
# 15. TOTAL PONDERADO DE OCUPADOS
# =====================================================

total_ocupados <- sum(
  weights(diseno_ocupados)
)

cat(
  "\nTotal ponderado de ocupados:",
  total_ocupados,
  "\n"
)

# =====================================================
# 16. EMPLEO ADECUADO POR PROVINCIA
# =====================================================

empleo_provincial <- survey::svyby(
  ~calidad_empleo,
  
  ~provincia,
  
  design = diseno_ocupados,
  
  FUN = survey::svymean,
  
  na.rm = TRUE,
  
  vartype = c("se", "ci"),
  
  level = 0.95,
  
  keep.names = FALSE
)

empleo_provincial <- as.data.frame(
  empleo_provincial
)

empleo_provincial <- empleo_provincial |>
  mutate(
    across(
      all_of(c(
        "calidad_empleo",
        "se",
        "ci_l",
        "ci_u"
      )),
      function(x) x * 100
    )
  ) |>
  rename(
    porcentaje = calidad_empleo,
    error_estandar_pp = se,
    limite_inferior = ci_l,
    limite_superior = ci_u
  )

cat("\n===== EMPLEO ADECUADO PROVINCIAL =====\n")

print(
  empleo_provincial,
  row.names = FALSE
)

stopifnot(nrow(empleo_provincial) == 24)

write.csv(
  empleo_provincial,
  "resultados/tablas/empleo_provincial_diseno.csv",
  row.names = FALSE
)

# =====================================================
# 17. EMPLEO SEGUN INTENSIDAD TURISTICA
# =====================================================

empleo_intensidad <- survey::svyby(
  ~calidad_empleo,
  
  ~nivel_turistico,
  
  design = diseno_ocupados,
  
  FUN = survey::svymean,
  
  na.rm = TRUE,
  
  vartype = c("se", "ci"),
  
  level = 0.95,
  
  keep.names = FALSE
)

empleo_intensidad <- as.data.frame(
  empleo_intensidad
)

empleo_intensidad <- empleo_intensidad |>
  mutate(
    across(
      all_of(c(
        "calidad_empleo",
        "se",
        "ci_l",
        "ci_u"
      )),
      function(x) x * 100
    )
  ) |>
  rename(
    porcentaje = calidad_empleo,
    error_estandar_pp = se,
    limite_inferior = ci_l,
    limite_superior = ci_u
  )

cat("\n===== EMPLEO E INTENSIDAD TURISTICA =====\n")

print(
  empleo_intensidad,
  row.names = FALSE
)

write.csv(
  empleo_intensidad,
  "resultados/tablas/empleo_intensidad_diseno.csv",
  row.names = FALSE
)

# Los intervalos anteriores reflejan
# incertidumbre del muestreo ENEMDU.
# No son pruebas causales del turismo.

# =====================================================
# 18. DISENO ALTERNATIVO SIN EMPLEO NO CLASIFICADO
# =====================================================

diseno_clasificados <- subset(
  diseno_completo,
  dominio_clasificados
)

stopifnot(
  nrow(diseno_clasificados$variables) ==
    161456
)

media_alternativa <- survey::svymean(
  ~calidad_empleo,
  design = diseno_clasificados,
  na.rm = TRUE
)

cat("\n===== DEFINICION LABORAL ALTERNATIVA =====\n")

print(media_alternativa)

# =====================================================
# 19. COMPARAR DEFINICIONES LABORALES
# =====================================================

comparacion <- data.frame(
  definicion = c(
    "Todos los ocupados",
    "Ocupados con empleo clasificado"
  ),
  
  observaciones = c(
    nrow(diseno_ocupados$variables),
    nrow(diseno_clasificados$variables)
  ),
  
  porcentaje = c(
    as.numeric(coef(media_nacional)),
    as.numeric(coef(media_alternativa))
  ) * 100,
  
  error_estandar_pp = c(
    as.numeric(survey::SE(media_nacional)),
    as.numeric(survey::SE(media_alternativa))
  ) * 100
)

print(comparacion, row.names = FALSE)

write.csv(
  comparacion,
  "resultados/tablas/comparacion_empleo_diseno.csv",
  row.names = FALSE
)

# =====================================================
# 20. EVALUAR EFECTO DEL DISENO
# =====================================================

# Comparacion frente a muestreo aleatorio
# simple con reemplazo.

media_deff <- survey::svymean(
  ~calidad_empleo,
  design = diseno_ocupados,
  deff = "replace",
  na.rm = TRUE
)

efecto_diseno <- as.numeric(
  survey::deff(media_deff)
)

cat("\n===== EFECTO DEL DISENO =====\n")

print(efecto_diseno)

write.csv(
  data.frame(
    indicador = "Empleo adecuado",
    deff = efecto_diseno
  ),
  "resultados/auditoria/efecto_diseno.csv",
  row.names = FALSE
)

# =====================================================
# 21. RESUMEN TECNICO DEL DISENO
# =====================================================

resumen_diseno <- data.frame(
  registros_totales =
    nrow(diseno_completo$variables),
  
  registros_ocupados =
    nrow(diseno_ocupados$variables),
  
  estratos =
    n_distinct(base_completa$estrato),
  
  upm =
    n_distinct(base_completa$upm),
  
  grados_libertad_completo =
    survey::degf(diseno_completo),
  
  grados_libertad_ocupados =
    survey::degf(diseno_ocupados),
  
  provincias =
    n_distinct(
      diseno_ocupados$variables$clave_provincia
    ),
  
  total_ponderado_ocupados =
    total_ocupados,
  
  empleo_adecuado =
    resultado_nacional$porcentaje,
  
  efecto_diseno =
    efecto_diseno
)

cat("\n===== RESUMEN TECNICO =====\n")

print(resumen_diseno, row.names = FALSE)

write.csv(
  resumen_diseno,
  "resultados/auditoria/resumen_diseno_muestral.csv",
  row.names = FALSE
)

# =====================================================
# 22. GUARDAR OBJETOS DEL DISENO
# =====================================================

saveRDS(
  diseno_completo,
  "datos/procesados/diseno_enemdu_completo.rds"
)

saveRDS(
  diseno_ocupados,
  "datos/procesados/diseno_enemdu_ocupados.rds"
)

saveRDS(
  diseno_clasificados,
  "datos/procesados/diseno_enemdu_clasificados.rds"
)

# Estos archivos contienen microdatos.
# No deben publicarse automaticamente.

# =====================================================
# 23. DOCUMENTACION METODOLOGICA
# =====================================================

notas <- c(
  "# Diseno muestral ENEMDU anual 2025",
  
  "",
  
  "Fuente: INEC, Diseno Muestral ENEMDU Anual 2025.",
  
  "Referencia: pagina 39, tabla 11.",
  
  paste0(
    "https://www.ecuadorencifras.gob.ec/",
    "documentos/web-inec/EMPLEO/2025/anual/",
    "Disenio_Muestral_ENEMDU_Anual_",
    "enero-diciembre_2025.pdf"
  ),
  
  "",
  
  "## Especificacion",
  
  "",
  
  "- UPM: upm.",
  
  "- Estratificacion: estrato.",
  
  "- Ponderacion: fexp.",
  
  "- Estimacion de varianzas por linealizacion.",
  
  "- Se conservan los pesos anuales originales.",
  
  "- El diseno se declara antes de seleccionar ocupados.",
  
  "- No se utiliza correccion por poblacion finita.",
  
  "",
  
  "## Cobertura",
  
  "",
  
  paste(
    "Registros completos:",
    nrow(diseno_completo$variables)
  ),
  
  paste(
    "Registros del dominio laboral:",
    nrow(diseno_ocupados$variables)
  ),
  
  paste(
    "Estratos observados:",
    n_distinct(base_completa$estrato)
  ),
  
  paste(
    "UPM observadas:",
    n_distinct(base_completa$upm)
  ),
  
  "",
  
  "## Limitaciones",
  
  "",
  
  "La variable dependiente aproxima la calidad laboral mediante empleo adecuado.",
  
  "El denominador corresponde a ocupados, no a la PEA.",
  
  "La composicion de los 150 estratos observados debe contrastarse con la documentacion oficial.",
  
  "La intensidad turistica varia entre 24 provincias.",
  
  "La inferencia muestral no sustituye el ajuste por dependencia territorial.",
  
  "Los resultados econometricos seran interpretados como asociaciones."
)

writeLines(
  notas,
  "documentacion/diseno_muestral.md"
)

# =====================================================
# 24. VALIDAR ARCHIVOS GENERADOS
# =====================================================

salidas <- c(
  "datos/procesados/diseno_enemdu_completo.rds",
  
  "datos/procesados/diseno_enemdu_ocupados.rds",
  
  "datos/procesados/diseno_enemdu_clasificados.rds",
  
  "resultados/tablas/empleo_nacional_diseno.csv",
  
  "resultados/tablas/empleo_provincial_diseno.csv",
  
  "resultados/tablas/empleo_intensidad_diseno.csv",
  
  "resultados/tablas/comparacion_empleo_diseno.csv",
  
  "resultados/auditoria/resumen_diseno_muestral.csv",
  
  "documentacion/diseno_muestral.md"
)

print(data.frame(
  archivo = salidas,
  existe = file.exists(salidas)
))

stopifnot(all(file.exists(salidas)))

# =====================================================
# 25. REGISTRAR VERSIONES DEL SOFTWARE
# =====================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo_08.txt"
)

# =====================================================
# 26. RESUMEN FINAL
# =====================================================

cat("\n========================================\n")
cat("SCRIPT 08 COMPLETADO CORRECTAMENTE\n")
cat("========================================\n")

cat(
  "Registros totales:",
  nrow(diseno_completo$variables),
  "\n"
)

cat(
  "Registros laborales:",
  nrow(diseno_ocupados$variables),
  "\n"
)

cat(
  "Estratos:",
  n_distinct(base_completa$estrato),
  "\n"
)

cat(
  "UPM:",
  n_distinct(base_completa$upm),
  "\n"
)

cat(
  "Grados de libertad:",
  survey::degf(diseno_completo),
  "\n"
)

cat(
  "Empleo adecuado ponderado:",
  resultado_nacional$porcentaje,
  "\n"
)

cat(
  "Error estandar en puntos porcentuales:",
  resultado_nacional$error_estandar_pp,
  "\n"
)

cat(
  "Limite inferior IC 95%:",
  resultado_nacional$limite_inferior,
  "\n"
)

cat(
  "Limite superior IC 95%:",
  resultado_nacional$limite_superior,
  "\n"
)

cat(
  "Efecto del diseno:",
  efecto_diseno,
  "\n"
)

cat("DISENO MUESTRAL CONFIGURADO\n")
cat("DOMINIO LABORAL SELECCIONADO\n")
cat("ERRORES ESTANDAR CALCULADOS\n")
cat("INTERVALOS DE CONFIANZA GENERADOS\n")
cat("BASES PARA MODELOS GUARDADAS\n")
cat("========================================\n")
