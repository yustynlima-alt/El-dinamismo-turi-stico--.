
# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# =====================================================
# SCRIPT 04: REVISION DE LAS FUENTES ORIGINALES
# =====================================================

library(haven)
library(readxl)
library(dplyr)
library(janitor)

# =====================================================
# 1. CONFIGURACION
# =====================================================

stopifnot(file.exists("_quarto.yml"))

dir.create(
  "resultados/auditoria",
  recursive = TRUE,
  showWarnings = FALSE
)

# =====================================================
# 2. UBICACION DE LOS ARCHIVOS ORIGINALES
# =====================================================

ruta_enemdu <- paste0(
  "datos/originales/ENEMDU/",
  "BDDenemdu_personas_2025_anual.sav"
)

ruta_catastro <- paste0(
  "datos/originales/MINTUR/",
  "1era-quincena-febrero-catastro-",
  "nacional-2025-banecuador.xlsx"
)

ruta_codigo <- paste0(
  "datos/originales/Codigo_original/",
  "Base de datos.R"
)

# Ubicacion alternativa si aun no se copiaron

ruta_anterior <- file.path(
  dirname(getwd()),
  "apagones-ecuador"
)

if (!file.exists(ruta_enemdu)) {
  
  ruta_enemdu <- file.path(
    ruta_anterior,
    "Base",
    "1_BDD_ENEMDU_2025_SPSS",
    "BDDenemdu_personas_2025_anual.sav"
  )
}

if (!file.exists(ruta_catastro)) {
  
  ruta_catastro <- file.path(
    ruta_anterior,
    "Base",
    paste0(
      "1era-quincena-febrero-catastro-",
      "nacional-2025-banecuador.xlsx"
    )
  )
}

if (!file.exists(ruta_codigo)) {
  
  ruta_codigo <- file.path(
    ruta_anterior,
    "Base de datos.R"
  )
}

archivos <- c(
  ruta_enemdu,
  ruta_catastro,
  ruta_codigo
)

cat("\n===== VERIFICACION DE FUENTES =====\n")

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =====================================================
# 3. REVISAR VARIABLES DE LA ENEMDU
# =====================================================

cat("\n===== ENEMDU ORIGINAL 2025 =====\n")

# Leer solo los metadatos para evitar sobrecargar RStudio

enemdu <- read_sav(
  ruta_enemdu,
  n_max = 0
) |>
  clean_names()

cat(
  "Numero de variables:",
  ncol(enemdu),
  "\n"
)

print(names(enemdu))

# =====================================================
# 4. RECUPERAR ETIQUETAS OFICIALES
# =====================================================

etiquetas <- vapply(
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

diccionario <- data.frame(
  variable = names(enemdu),
  descripcion = unname(etiquetas)
)

write.csv(
  diccionario,
  "resultados/auditoria/diccionario_enemdu_2025.csv",
  row.names = FALSE
)

# =====================================================
# 5. IDENTIFICAR VARIABLES DEL DISENO MUESTRAL
# =====================================================

cat("\n===== DISENO MUESTRAL =====\n")

patron_muestral <- paste(
  "estrat",
  "upm",
  "psu",
  "conglomer",
  "fexp",
  "ponder",
  "expansion",
  "expansión",
  "unidad primaria",
  "segmento",
  sep = "|"
)

diseno <- diccionario |>
  filter(
    grepl(
      patron_muestral,
      paste(variable, descripcion),
      ignore.case = TRUE
    )
  )

print(diseno, row.names = FALSE)

write.csv(
  diseno,
  "resultados/auditoria/diseno_muestral_2025.csv",
  row.names = FALSE
)

# =====================================================
# 6. IDENTIFICAR VARIABLES LABORALES
# =====================================================

cat("\n===== VARIABLES LABORALES =====\n")

patron_laboral <- paste(
  "condact",
  "condicion de actividad",
  "condición de actividad",
  "empleo adecuado",
  "ocupado",
  "subempleo",
  "desempleo",
  "ingreso laboral",
  "horas trabajadas",
  sep = "|"
)

laborales <- diccionario |>
  filter(
    grepl(
      patron_laboral,
      paste(variable, descripcion),
      ignore.case = TRUE
    )
  )

print(laborales, row.names = FALSE)

write.csv(
  laborales,
  "resultados/auditoria/variables_laborales.csv",
  row.names = FALSE
)

# =====================================================
# 7. REVISAR IDENTIFICADORES
# =====================================================

cat("\n===== IDENTIFICADORES =====\n")

identificadores <- diccionario |>
  filter(
    grepl(
      paste(
        "identificador",
        "id_persona",
        "id_hogar",
        "id_vivienda",
        "panel",
        "periodo",
        "provincia",
        "^(anio|ano|mes)($|_)",
        sep = "|"
      ),
      paste(variable, descripcion),
      ignore.case = TRUE
    )
  )

print(identificadores, row.names = FALSE)

# =====================================================
# 8. REVISAR ETIQUETAS DE CONDICION DE ACTIVIDAD
# =====================================================

if ("condact" %in% names(enemdu)) {
  
  cat("\n===== CODIFICACION DE CONDACT =====\n")
  
  print(attr(
    enemdu$condact,
    "labels"
  ))
  
}

# =====================================================
# 9. REVISAR CATASTRO TURISTICO
# =====================================================

cat("\n===== CATASTRO TURISTICO =====\n")

hojas <- excel_sheets(ruta_catastro)

print(hojas)

for (hoja in hojas) {
  
  cat("\nHOJA:", hoja, "\n")
  
  encabezado <- read_excel(
    ruta_catastro,
    sheet = hoja,
    n_max = 5
  ) |>
    clean_names()
  
  print(names(encabezado))
  
}

# =====================================================
# 10. IDENTIFICAR VERSIONES MEDIANTE MD5
# =====================================================

cat("\n===== INVENTARIO DE FUENTES =====\n")

inventario_fuentes <- data.frame(
  
  archivo = basename(archivos),
  
  peso_MB = round(
    file.info(archivos)$size / 1024^2,
    3
  ),
  
  md5 = unname(
    tools::md5sum(archivos)
  )
)

print(inventario_fuentes)

write.csv(
  inventario_fuentes,
  "resultados/auditoria/fuentes_originales_md5.csv",
  row.names = FALSE
)

# =====================================================
# 11. REGISTRO DE LA SESION
# =====================================================

capture.output(
  sessionInfo(),
  file = "resultados/auditoria/sessionInfo_04.txt"
)

# =====================================================
# 12. FINALIZACION
# =====================================================

cat("\n========================================\n")
cat("SCRIPT 04 COMPLETADO\n")
cat("DICCIONARIO ENEMDU RECUPERADO\n")
cat("VARIABLES MUESTRALES IDENTIFICADAS")
cat(" COMO CANDIDATAS\n")
cat("CATASTRO REVISADO\n")
cat("FUENTES ORIGINALES SIN MODIFICACIONES\n")
cat("========================================\n")
