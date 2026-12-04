# =====================================================
# ISSUE #1
# 35A. AUDITORIA DE BASES Y DICCIONARIO DE VARIABLES
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
cat("\n====================================\n")
cat("35A. AUDITORIA DE BASES RECONSTRUIDAS\n")
cat("====================================\n")
# ===================================================
# 1. RECUPERAR VALIDACIONES ANTERIORES
# ===================================================
laboral <- read.csv(
file.path(carpeta, "validacion_inec_32.csv")
)
catastro <- read.csv(
file.path(carpeta, "validacion_catastro_33b.csv")
)
poblacion <- read.csv(
file.path(carpeta, "controles_poblacion_34b.csv")
)
stopifnot(
all(laboral$coincide),
all(catastro$coincide[
!is.na(catastro$esperado)
]),
all(poblacion$correcto)
)
cat("Validacion laboral: CORRECTA\n")
cat("Validacion catastro: CORRECTA\n")
cat("Validacion poblacional: CORRECTA\n")
# ===================================================
# 2. INVENTARIO DE BASES PROCESADAS
# ===================================================
archivos <- list.files(
"datos/procesados",
pattern = "\\.rds$",
full.names = TRUE,
recursive = TRUE
)
stopifnot(length(archivos) > 0)
inventario <- data.frame(
archivo = archivos,
MB = round(
file.info(archivos)$size / 1024^2,
2
)
)
cat("\n===== ARCHIVOS PROCESADOS =====\n")
print(inventario, row.names = FALSE)
# Excluir objetos de modelos para ahorrar memoria
revisar <- archivos[
!grepl(
"modelo|ajuste|robustez",
basename(archivos),
ignore.case = TRUE
)
]
stopifnot(length(revisar) > 0)
protegidos <- c(
"renv.lock",
"datos/BASE DE DATOS.xlsx",
revisar,
list.files(
"resultados/tablas/finales",
pattern = "\\.csv$",
full.names = TRUE
)
)
md5_original <- tools::md5sum(protegidos)
# ===================================================
# 3. FUNCIONES AUXILIARES
# ===================================================
convertir_numero <- function(x) {
if (inherits(x, "haven_labelled")) {
x <- haven::zap_labels(x)
}
if (is.factor(x)) {
x <- as.character(x)
}
suppressWarnings(as.numeric(x))
}
diccionarios <- list()
estructuras <- list()
validaciones <- list()
# ===================================================
# 4. REVISAR CADA BASE POR SEPARADO
# ===================================================
for (a in revisar) {
cat("\n------------------------------------\n")
cat("ARCHIVO:", basename(a), "\n")
cat("------------------------------------\n")
base <- tryCatch(
readRDS(a),
error = function(e) {
cat("Error de lectura:",
conditionMessage(e), "\n")
NULL
}
)
if (!is.data.frame(base)) {
cat("No es una base tabular; se omite.\n")
rm(base)
gc()
next
}
cat("Filas:", nrow(base), "\n")
cat("Columnas:", ncol(base), "\n")
print(names(base))
# Inventario estructural
estructuras[[length(estructuras) + 1]] <-
data.frame(
archivo = a,
filas = nrow(base),
columnas = ncol(base),
contiene_id = "id_persona" %in% names(base),
contiene_condact = "condact" %in% names(base),
contiene_calidad_empleo =
"calidad_empleo" %in% names(base),
contiene_fexp = "fexp" %in% names(base)
)
# Diccionario sin exportar valores individuales
diccionario <- data.frame(
archivo = basename(a),
variable = names(base),
tipo = vapply(
base,
function(x) {
paste(class(x), collapse = "/")
},
character(1)
),
faltantes = vapply(
base,
function(x) sum(is.na(x)),
numeric(1)
),
porcentaje_faltantes = vapply(
base,
function(x) {
mean(is.na(x)) * 100
},
numeric(1)
),
etiqueta = vapply(
base,
function(x) {
e <- attr(x, "label")
if (is.null(e)) {
""
} else {
paste(e, collapse = " ")
}
},
character(1)
)
)
diccionarios[[length(diccionarios) + 1]] <-
diccionario
# =================================================
# 5. VALIDAR VARIABLE DEPENDIENTE
# =================================================
if ("calidad_empleo" %in% names(base)) {
y <- convertir_numero(
base$calidad_empleo
)
cat("\n===== CALIDAD DEL EMPLEO =====\n")
print(table(y, useNA = "ifany"))
dominio <- rep(TRUE, nrow(base))
errores_codificacion <- NA_integer_
evaluados <- NA_integer_
if ("condact" %in% names(base)) {
condicion <- convertir_numero(
base$condact
)
dominio <- condicion %in% 1:6
if ("p03" %in% names(base)) {
edad <- convertir_numero(base$p03)
dominio <- dominio &
!is.na(edad) &
edad >= 15
} else if ("edad" %in% names(base)) {
edad <- convertir_numero(base$edad)
dominio <- dominio &
!is.na(edad) &
edad >= 15
}
esperado <- as.integer(
condicion[dominio] == 1
)
evaluados <- sum(dominio)
errores_codificacion <- sum(
is.na(y[dominio]) |
y[dominio] != esperado
)
cat("\nCondact frente a calidad_empleo:\n")
print(table(
condicion[dominio],
y[dominio],
useNA = "ifany"
))
cat(
"Registros evaluados:",
evaluados,
"\n"
)
cat(
"Errores de codificacion:",
errores_codificacion,
"\n"
)
}
# ===============================================
# 6. VALIDACION DE PONDERACIONES
# ===============================================
porcentaje_ponderado <- NA_real_
suma_fexp <- NA_real_
pesos_validos <- NA
if ("fexp" %in% names(base)) {
peso <- convertir_numero(
base$fexp
)
pesos_validos <- all(
is.finite(peso[dominio]) &
peso[dominio] > 0
)
suma_fexp <- sum(
peso[dominio],
na.rm = TRUE
)
if (
pesos_validos &&
any(dominio) &&
all(y[dominio] %in% 0:1)
) {
porcentaje_ponderado <- 100 *
weighted.mean(
y[dominio],
peso[dominio]
)
}
cat(
"Suma de factores de expansion:",
suma_fexp,
"\n"
)
cat(
"Empleo adecuado ponderado:",
porcentaje_ponderado,
"%\n"
)
}
# ===============================================
# 7. VALIDAR IDENTIFICADORES
# ===============================================
id_duplicados <- NA_integer_
id_faltantes <- NA_integer_
if ("id_persona" %in% names(base)) {
identificador <- base$id_persona
id_duplicados <- sum(
duplicated(identificador)
)
id_faltantes <- sum(
is.na(identificador) |
trimws(as.character(identificador)) == ""
)
cat(
"Identificadores duplicados:",
id_duplicados,
"\n"
)
cat(
"Identificadores faltantes:",
id_faltantes,
"\n"
)
}
validaciones[[length(validaciones) + 1]] <-
data.frame(
archivo = a,
registros_totales = nrow(base),
registros_dominio = sum(dominio),
adecuado = sum(y[dominio] == 1, na.rm = TRUE),
no_adecuado = sum(y[dominio] == 0, na.rm = TRUE),
faltantes = sum(is.na(y[dominio])),
codigos_invalidos = sum(
!is.na(y[dominio]) &
!y[dominio] %in% 0:1
),
codificacion_evaluados = evaluados,
errores_codificacion = errores_codificacion,
suma_fexp = suma_fexp,
pesos_validos = pesos_validos,
adecuado_ponderado = porcentaje_ponderado,
id_duplicados = id_duplicados,
id_faltantes = id_faltantes
)
}
rm(base)
gc()
}
# ===================================================
# 8. GUARDAR DICCIONARIOS Y VALIDACIONES
# ===================================================
stopifnot(length(estructuras) > 0)
estructura_final <- do.call(
rbind,
estructuras
)
diccionario_final <- do.call(
rbind,
diccionarios
)
write.csv(
inventario,
file.path(carpeta, "inventario_bases_35a.csv"),
row.names = FALSE
)
write.csv(
estructura_final,
file.path(carpeta, "estructura_bases_35a.csv"),
row.names = FALSE
)
write.csv(
diccionario_final,
file.path(carpeta, "diccionario_integral_35a.csv"),
row.names = FALSE,
fileEncoding = "UTF-8"
)
cat("\n===== ESTRUCTURA CONSOLIDADA =====\n")
print(estructura_final, row.names = FALSE)
if (length(validaciones) > 0) {
validacion_final <- do.call(
rbind,
validaciones
)
write.csv(
validacion_final,
file.path(
carpeta,
"validacion_calidad_empleo_35a.csv"
),
row.names = FALSE
)
cat("\n===== VALIDACION CONSOLIDADA =====\n")
print(validacion_final, row.names = FALSE)
}
# ===================================================
# 9. IDENTIFICAR UNIONES Y TRANSFORMACIONES
# ===================================================
scripts <- c(
"scripts/05_validacion_microdatos.R",
"scripts/06_reconstruccion_base.R",
"scripts/07_indice_turistico.R"
)
cat("\n===== TRAZABILIDAD DE LA RECONSTRUCCION =====\n")
trazabilidad <- list()
for (s in scripts) {
codigo <- readLines(
s,
encoding = "UTF-8",
warn = FALSE
)
lineas <- grep(
paste0(
"left_join\\(|inner_join\\(|",
"anti_join\\(|merge\\(|",
"calidad_empleo\\s*=|",
"id_persona\\s*=|",
"saveRDS\\(|readRDS\\(|",
"by\\s*="
),
codigo,
perl = TRUE
)
trazabilidad[[length(trazabilidad) + 1]] <-
data.frame(
script = basename(s),
linea = lineas,
codigo = codigo[lineas]
)
cat("\nSCRIPT:", basename(s), "\n")
cat(
paste0(lineas, ": ", codigo[lineas]),
sep = "\n"
)
}
write.csv(
do.call(rbind, trazabilidad),
file.path(carpeta, "trazabilidad_uniones_35a.csv"),
row.names = FALSE,
fileEncoding = "UTF-8"
)
# ===================================================
# 10. DOCUMENTAR VALIDACION POBLACIONAL
# ===================================================
writeLines(
enc2utf8(c(
"# Validacion oficial de las proyecciones",
"",
paste("Fecha:", Sys.Date()),
"",
"Fuente: INEC, Estimaciones y Proyecciones,",
"Revision 2024.",
"",
"Tabulado: Tabulados_Estimacion_Proyeccion_v2.xlsx.",
"",
"- Hoja 2.1: edad simple.",
"- Hoja 2.2: grupos quinquenales.",
"- Columna DE: 2024.",
"- Columna DH: 2025.",
"- Concordancia entre hojas: 48 de 48.",
"- Concordancia con nuestra base: 48 de 48.",
"- Poblacion 2024: 17966573.",
"- Poblacion 2025: 18103660.",
"- Diferencias: cero.",
"",
"La limitacion de concordancia poblacional",
"registrada en la auditoria 30B queda resuelta.",
"",
"No se modificaron las cifras utilizadas",
"en los modelos econometricos."
)),
"documentacion/validacion_poblacional_34b.md",
useBytes = TRUE
)
# ===================================================
# 11. COMPROBAR INTEGRIDAD
# ===================================================
intactos <- identical(
md5_original,
tools::md5sum(protegidos)
)
stopifnot(intactos)
cat("\n===== RESUMEN FINAL =====\n")
cat(
"Bases tabulares revisadas:",
nrow(estructura_final), "\n"
)
cat(
"Variables documentadas entre todas las bases:",
nrow(diccionario_final), "\n"
)
cat(
"Bases con calidad_empleo:",
length(validaciones), "\n"
)
cat(
"Archivos protegidos intactos:",
intactos, "\n"
)
cat("\n====================================\n")
cat("AUDITORIA DE BASES 35A TERMINADA\n")
cat("====================================\n")
cat("No se modificaron las bases procesadas.\n")
cat("No se modifico renv.lock.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
