# =====================================================
# ISSUE #1
# 34B. CONTRASTE COMPLETO DE PROYECCIONES CON INEC
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
archivo <- paste0(
"datos/originales/Poblacion/",
"proyecciones_extraidas_pobecu.csv"
)
excel <- paste0(
"documentacion/fuentes_oficiales/",
"Tabulados_Estimacion_Proyeccion_v2.xlsx"
)
stopifnot(
file.exists(archivo),
file.exists(excel)
)
protegidos <- c(archivo, excel, "renv.lock")
md5_original <- tools::md5sum(protegidos)
cat("\n====================================\n")
cat("34B. CONTRASTE POBLACIONAL COMPLETO\n")
cat("====================================\n")
# ===================================================
# 1. CARGAR POBLACION UTILIZADA
# ===================================================
poblacion <- read.csv(
archivo,
stringsAsFactors = FALSE,
fileEncoding = "UTF-8"
)
poblacion$dpa_provin <- sprintf(
"%02d",
as.integer(poblacion$dpa_provin)
)
stopifnot(
nrow(poblacion) == 48,
!anyDuplicated(
poblacion[, c("dpa_provin", "anio")]
)
)
# ===================================================
# 2. FUNCIONES AUXILIARES
# ===================================================
normalizar <- function(x) {
x <- as.character(x)
x <- iconv(
x,
from = "",
to = "ASCII//TRANSLIT"
)
tolower(trimws(x))
}
columna_excel <- function(n) {
resultado <- ""
while (n > 0) {
resto <- (n - 1) %% 26
resultado <- paste0(
LETTERS[resto + 1],
resultado
)
n <- (n - 1) %/% 26
}
resultado
}
# ===================================================
# 3. EXTRAER POBLACION DEL TABULADO OFICIAL
# ===================================================
extraer_poblacion <- function(hoja, paso) {
cat("\n====================================\n")
cat("PROCESANDO HOJA:", hoja, "\n")
cat("====================================\n")
datos <- readxl::read_excel(
excel,
sheet = hoja,
range = cellranger::cell_limits(
c(13, 1),
c(NA, NA)
),
col_names = FALSE,
col_types = "text",
.name_repair = "minimal"
)
m <- as.matrix(datos)
cat("Filas importadas:", nrow(m), "\n")
cat("Columnas importadas:", ncol(m), "\n")
# Encabezados de las filas 13, 14 y 15
encabezado <- normalizar(m[1, ])
anios <- suppressWarnings(
as.integer(trimws(m[2, ]))
)
sexo <- normalizar(m[3, ])
# Completar encabezados de anios combinados
ultimo <- NA_integer_
for (j in seq_along(anios)) {
if (!is.na(anios[j])) {
ultimo <- anios[j]
} else {
anios[j] <- ultimo
}
}
# Identificar variables provinciales y edad
col_codigo <- which(
encabezado %in% "codigo provincia"
)
col_provincia <- which(
encabezado %in% "provincia"
)
col_edad <- which(
!is.na(encabezado) &
grepl("^edad", encabezado)
)
stopifnot(
length(col_codigo) == 1,
length(col_provincia) == 1,
length(col_edad) == 1
)
# Identificar columnas de poblacion total
col_2024 <- which(
anios == 2024 &
sexo %in% "total"
)
col_2025 <- which(
anios == 2025 &
sexo %in% "total"
)
stopifnot(
length(col_2024) == 1,
length(col_2025) == 1
)
columnas <- data.frame(
hoja = hoja,
anio = c(2024, 2025),
posicion = c(col_2024, col_2025),
columna_excel = c(
columna_excel(col_2024),
columna_excel(col_2025)
)
)
cat("\n===== COLUMNAS IDENTIFICADAS =====\n")
print(columnas, row.names = FALSE)
# =================================================
# 4. SELECCIONAR FILAS DE EDAD
# =================================================
cuerpo <- m[-(1:3), , drop = FALSE]
codigo <- suppressWarnings(
as.integer(cuerpo[, col_codigo])
)
edad <- trimws(cuerpo[, col_edad])
# Excluir subtotales, totales y notas.
# Conservar categorias que comienzan con una edad.
incluir <- (
!is.na(codigo) &
codigo %in% 1:24 &
!is.na(edad) &
grepl("^[0-9]+", edad)
)
cuerpo <- cuerpo[incluir, , drop = FALSE]
edad <- edad[incluir]
edad_inicial <- as.integer(
sub("^([0-9]+).*$", "\\1", edad)
)
base <- data.frame(
dpa_provin = sprintf(
"%02d",
as.integer(cuerpo[, col_codigo])
),
provincia = cuerpo[, col_provincia],
edad = edad,
edad_inicial = edad_inicial,
poblacion_2024 = suppressWarnings(
as.numeric(cuerpo[, col_2024])
),
poblacion_2025 = suppressWarnings(
as.numeric(cuerpo[, col_2025])
),
stringsAsFactors = FALSE
)
cat("\n===== CATEGORIAS DE EDAD =====\n")
print(unique(base$edad))
# =================================================
# 5. VALIDAR COBERTURA DE EDADES Y PROVINCIAS
# =================================================
stopifnot(
!anyNA(base),
setequal(
base$dpa_provin,
sprintf("%02d", 1:24)
),
all(base$poblacion_2024 >= 0),
all(base$poblacion_2025 >= 0),
!anyDuplicated(
base[, c("dpa_provin", "edad_inicial")]
)
)
edades_provincia <- split(
base$edad_inicial,
base$dpa_provin
)
edades_correctas <- vapply(
edades_provincia,
function(x) {
identical(
sort(x),
seq.int(
0L,
max(x),
by = paso
)
)
},
logical(1)
)
cantidad_edades <- lengths(
edades_provincia
)
stopifnot(
all(edades_correctas),
length(unique(cantidad_edades)) == 1
)
cat(
"Provincias con edades consecutivas:",
sum(edades_correctas),
"de 24\n"
)
cat(
"Categorias de edad por provincia:",
unique(cantidad_edades),
"\n"
)
# =================================================
# 6. AGREGAR POBLACION PROVINCIAL
# =================================================
total <- aggregate(
cbind(
poblacion_2024,
poblacion_2025
) ~ dpa_provin,
data = base,
FUN = sum
)
resultado <- rbind(
data.frame(
dpa_provin = total$dpa_provin,
anio = 2024,
poblacion_oficial = total$poblacion_2024
),
data.frame(
dpa_provin = total$dpa_provin,
anio = 2025,
poblacion_oficial = total$poblacion_2025
)
)
stopifnot(
nrow(resultado) == 48,
!anyDuplicated(
resultado[, c("dpa_provin", "anio")]
)
)
cat("\n===== SUMA NACIONAL DE LA HOJA =====\n")
print(
aggregate(
poblacion_oficial ~ anio,
data = resultado,
FUN = sum
),
row.names = FALSE
)
list(
poblacion = resultado,
columnas = columnas
)
}
# ===================================================
# 7. VALIDACION PRINCIPAL: EDAD SIMPLE
# ===================================================
oficial_21 <- extraer_poblacion(
hoja = "2.1",
paso = 1L
)
gc()
# ===================================================
# 8. VALIDACION CRUZADA: GRUPOS QUINQUENALES
# ===================================================
oficial_22 <- extraer_poblacion(
hoja = "2.2",
paso = 5L
)
gc()
# ===================================================
# 9. COMPARAR AMBAS FUENTES OFICIALES
# ===================================================
contraste_oficial <- merge(
oficial_21$poblacion,
oficial_22$poblacion,
by = c("dpa_provin", "anio"),
all = TRUE,
suffixes = c("_21", "_22")
)
stopifnot(nrow(contraste_oficial) == 48)
contraste_oficial$diferencia <- (
contraste_oficial$poblacion_oficial_21 -
contraste_oficial$poblacion_oficial_22
)
contraste_oficial$coincide <- (
contraste_oficial$diferencia == 0
)
cat("\n===== CONCORDANCIA ENTRE HOJAS OFICIALES =====\n")
cat(
"Cifras concordantes:",
sum(contraste_oficial$coincide, na.rm = TRUE),
"de 48\n"
)
print(
contraste_oficial[
is.na(contraste_oficial$coincide) |
!contraste_oficial$coincide,
],
row.names = FALSE
)
write.csv(
contraste_oficial,
file.path(carpeta, "contraste_hojas_inec_34b.csv"),
row.names = FALSE
)
# ===================================================
# 10. COMPARAR CON NUESTRA BASE POBLACIONAL
# ===================================================
contraste <- merge(
poblacion,
oficial_21$poblacion,
by = c("dpa_provin", "anio"),
all = TRUE
)
stopifnot(nrow(contraste) == 48)
contraste$diferencia <- (
contraste$poblacion -
contraste$poblacion_oficial
)
contraste$diferencia_porcentual <- (
contraste$diferencia /
contraste$poblacion_oficial
) * 100
contraste$coincide <- (
contraste$diferencia == 0
)
contraste <- contraste[
order(
contraste$dpa_provin,
contraste$anio
),
]
cat("\n===== CONTRASTE DE LAS 48 CIFRAS =====\n")
print(contraste, row.names = FALSE)
write.csv(
contraste,
file.path(carpeta, "contraste_completo_inec_34b.csv"),
row.names = FALSE,
fileEncoding = "UTF-8"
)
# ===================================================
# 11. COMPARACION NACIONAL
# ===================================================
nacional <- aggregate(
cbind(
poblacion,
poblacion_oficial
) ~ anio,
data = contraste,
FUN = sum
)
nacional$diferencia <- (
nacional$poblacion -
nacional$poblacion_oficial
)
cat("\n===== COMPARACION NACIONAL =====\n")
print(nacional, row.names = FALSE)
write.csv(
nacional,
file.path(carpeta, "contraste_nacional_34b.csv"),
row.names = FALSE
)
# ===================================================
# 12. GUARDAR COLUMNAS UTILIZADAS
# ===================================================
write.csv(
rbind(
oficial_21$columnas,
oficial_22$columnas
),
file.path(carpeta, "columnas_inec_34b.csv"),
row.names = FALSE
)
# ===================================================
# 13. CONTROLES DEFINITIVOS
# ===================================================
intacto <- identical(
md5_original,
tools::md5sum(protegidos)
)
controles <- data.frame(
control = c(
"48 cifras oficiales disponibles",
"48 cifras comparadas entre hojas oficiales",
"48 cifras comparadas con nuestra base",
"Concordancia entre hojas oficiales",
"Concordancia con nuestra base",
"Concordancia nacional",
"Archivos originales y lockfile intactos"
),
correcto = c(
nrow(oficial_21$poblacion) == 48,
nrow(contraste_oficial) == 48 &&
!anyNA(contraste_oficial),
nrow(contraste) == 48 &&
!anyNA(contraste),
isTRUE(all(contraste_oficial$coincide)),
isTRUE(all(contraste$coincide)),
isTRUE(all(nacional$diferencia == 0)),
intacto
)
)
cat("\n===== CONTROLES DEFINITIVOS =====\n")
print(controles, row.names = FALSE)
write.csv(
controles,
file.path(carpeta, "controles_poblacion_34b.csv"),
row.names = FALSE
)
# ===================================================
# 14. MOSTRAR DIFERENCIAS SI EXISTEN
# ===================================================
diferencias <- contraste[
is.na(contraste$coincide) |
!contraste$coincide,
]
cat("\n===== DIFERENCIAS DETECTADAS =====\n")
print(diferencias, row.names = FALSE)
# ===================================================
# 15. RESUMEN FINAL
# ===================================================
cat("\n===== RESUMEN FINAL =====\n")
cat(
"Concordancia entre hojas oficiales:",
sum(contraste_oficial$coincide, na.rm = TRUE),
"de 48\n"
)
cat(
"Concordancia con nuestra base:",
sum(contraste$coincide, na.rm = TRUE),
"de 48\n"
)
cat(
"Controles correctos:",
sum(controles$correcto),
"de", nrow(controles), "\n"
)
cat("Archivos originales intactos:", intacto, "\n")
cat("\n====================================\n")
if (all(controles$correcto)) {
cat("VALIDACION POBLACIONAL COMPLETA CORRECTA\n")
} else {
cat("VALIDACION POBLACIONAL REQUIERE REVISION\n")
}
cat("====================================\n")
cat("No se modificaron las bases originales.\n")
cat("No se modifico renv.lock.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
