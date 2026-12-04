
# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =====================================================
# SCRIPT 01: AUDITORIA DE LA BASE DE DATOS
# =====================================================

library(readxl)
library(dplyr)
library(janitor)

# =====================================================
# 1. CONFIGURACION DEL PROYECTO
# =====================================================

stopifnot(file.exists("_quarto.yml"))

dir.create(
  "resultados/auditoria",
  recursive = TRUE,
  showWarnings = FALSE
)

# =====================================================
# 2. IMPORTAR BASE DE DATOS
# =====================================================

ruta <- "datos/BASE DE DATOS.xlsx"

stopifnot(file.exists(ruta))

cat("\n===== ARCHIVO UTILIZADO =====\n")

print(ruta)

cat("\n===== HOJAS DEL EXCEL =====\n")

print(excel_sheets(ruta))

datos <- read_excel(ruta, sheet = 1) |>
  clean_names()

# =====================================================
# 3. DIMENSIONES DE LA BASE
# =====================================================

cat("\n===== DIMENSIONES =====\n")

cat("Observaciones:", nrow(datos), "\n")
cat("Variables:", ncol(datos), "\n")

# =====================================================
# 4. VARIABLES DISPONIBLES
# =====================================================

cat("\n===== VARIABLES =====\n")

print(names(datos))

# =====================================================
# 5. DICCIONARIO DE VARIABLES
# =====================================================

diccionario <- data.frame(
  
  variable = names(datos),
  
  tipo = sapply(datos, function(x) {
    paste(class(x), collapse = ", ")
  }),
  
  faltantes = sapply(datos, function(x) {
    sum(is.na(x))
  }),
  
  porcentaje_faltante = sapply(datos, function(x) {
    round(mean(is.na(x)) * 100, 2)
  }),
  
  valores_distintos = sapply(datos, function(x) {
    n_distinct(x, na.rm = TRUE)
  })
)

print(diccionario, row.names = FALSE)

write.csv(
  diccionario,
  "resultados/auditoria/diccionario_variables.csv",
  row.names = FALSE
)

# =====================================================
# 6. FILAS IDENTICAS
# =====================================================

cat("\n===== FILAS IDENTICAS =====\n")

print(sum(duplicated(datos)))

# No eliminar automaticamente:
# pueden corresponder a diferentes personas.

# =====================================================
# 7. CALIDAD DEL EMPLEO
# =====================================================

cat("\n===== CALIDAD DEL EMPLEO =====\n")

if ("calidad_empleo" %in% names(datos)) {
  
  print(table(
    datos$calidad_empleo,
    useNA = "always"
  ))
  
  cat("\nPorcentajes sin ponderar:\n")
  
  print(round(
    prop.table(table(
      datos$calidad_empleo
    )) * 100,
    2
  ))
  
}

# =====================================================
# 8. FACTORES DE EXPANSION
# =====================================================

cat("\n===== FACTORES DE EXPANSION =====\n")

if ("fexp" %in% names(datos)) {
  
  print(summary(datos$fexp))
  
  if (is.numeric(datos$fexp)) {
    
    cat(
      "Factores no positivos:",
      sum(datos$fexp <= 0, na.rm = TRUE),
      "\n"
    )
    
    cat(
      "Factores no finitos:",
      sum(!is.finite(datos$fexp)),
      "\n"
    )
    
  }
  
}

# =====================================================
# 9. DISENO MUESTRAL
# =====================================================

cat("\n===== VARIABLES DEL DISENO MUESTRAL =====\n")

muestrales <- grep(
  "estrat|upm|psu|conglomer|fexp|peso|factor",
  names(datos),
  value = TRUE,
  ignore.case = TRUE
)

print(muestrales)

# =====================================================
# 10. PERIODOS DE ESTUDIO
# =====================================================

cat("\n===== PERIODOS =====\n")

temporales <- grep(
  "anio|ano|year|periodo|mes|fecha",
  names(datos),
  value = TRUE
)

print(temporales)

for (v in temporales) {
  
  cat("\nVariable:", v, "\n")
  
  print(head(unique(datos[[v]]), 30))
  
}

# =====================================================
# 11. COBERTURA PROVINCIAL
# =====================================================

cat("\n===== COBERTURA PROVINCIAL =====\n")

if ("provincia" %in% names(datos)) {
  
  cobertura <- datos |>
    count(provincia, name = "observaciones")
  
  print(cobertura, n = Inf)
  
  cat(
    "Numero de provincias:",
    n_distinct(datos$provincia, na.rm = TRUE),
    "\n"
  )
  
  write.csv(
    cobertura,
    "resultados/auditoria/cobertura_provincial.csv",
    row.names = FALSE
  )
  
}

# =====================================================
# 12. INDICADORES TURISTICOS
# =====================================================

cat("\n===== INDICADORES TURISTICOS =====\n")

turismo <- grep(
  "turis|establec|alojam|hotel|entrada|poblacion",
  names(datos),
  value = TRUE
)

print(turismo)

for (v in turismo) {
  
  cat("\nVariable:", v, "\n")
  
  print(summary(datos[[v]]))
  
  if (is.numeric(datos[[v]])) {
    
    cat(
      "Valores iguales a cero:",
      sum(datos[[v]] == 0, na.rm = TRUE),
      "\n"
    )
    
    cat(
      "Valores negativos:",
      sum(datos[[v]] < 0, na.rm = TRUE),
      "\n"
    )
    
  }
  
}

# =====================================================
# 13. CONSISTENCIA TURISTICA PROVINCIAL
# =====================================================

cat("\n===== CONSISTENCIA TURISTICA =====\n")

if ("provincia" %in% names(datos) &&
    length(turismo) > 0) {
  
  consistencia <- datos |>
    group_by(provincia) |>
    summarise(
      across(
        all_of(turismo),
        ~ n_distinct(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    )
  
  print(consistencia, n = Inf, width = Inf)
  
  write.csv(
    consistencia,
    "resultados/auditoria/consistencia_turismo.csv",
    row.names = FALSE
  )
  
}

# Esta comprobacion es preliminar.
# Si existen varios periodos, se debera comprobar
# la consistencia por provincia y periodo.

# =====================================================
# 14. VARIABLES DE CONTROL
# =====================================================

cat("\n===== VARIABLES DE CONTROL =====\n")

controles <- intersect(
  c(
    "edad",
    "sexo",
    "mujer",
    "educacion",
    "area",
    "urbano",
    "ingreso",
    "horas",
    "condact"
  ),
  names(datos)
)

for (v in controles) {
  
  cat("\nVariable:", v, "\n")
  
  print(summary(datos[[v]]))
  
}

# =====================================================
# 15. RESUMEN GENERAL
# =====================================================

cat("\n===== RESUMEN GENERAL =====\n")

print(summary(datos))

# =====================================================
# 16. INVENTARIO DE LA BASE
# =====================================================

inventario <- data.frame(
  archivo = ruta,
  peso_MB = round(file.info(ruta)$size / 1024^2, 2),
  observaciones = nrow(datos),
  variables = ncol(datos),
  md5 = unname(tools::md5sum(ruta))
)

write.csv(
  inventario,
  "resultados/auditoria/inventario_base.csv",
  row.names = FALSE
)

# =====================================================
# 17. VERSIONES DEL SOFTWARE
# =====================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo.txt"
)

# =====================================================
# 18. FINALIZACION
# =====================================================

cat("\n========================================\n")
cat("AUDITORIA COMPLETADA CORRECTAMENTE\n")
cat("NO SE MODIFICO LA BASE ORIGINAL\n")
cat("RESULTADOS GUARDADOS EN:\n")
cat("resultados/auditoria\n")
cat("========================================\n")
