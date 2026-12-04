# =====================================================
# ISSUE #1
# 34A. VALIDACION DE PROYECCIONES POBLACIONALES
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
archivo <- paste0(
"datos/originales/Poblacion/",
"proyecciones_extraidas_pobecu.csv"
)
stopifnot(file.exists(archivo))
md5_original <- tools::md5sum(archivo)
cat("\n====================================\n")
cat("34A. VALIDACION POBLACIONAL\n")
cat("====================================\n")
# ===================================================
# 1. LEER PROYECCIONES UTILIZADAS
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
poblacion <- poblacion[
order(
poblacion$dpa_provin,
poblacion$anio
),
]
cat("\n===== POBLACION PROVINCIAL =====\n")
print(poblacion, row.names = FALSE)
# ===================================================
# 2. CONTROLES DE COBERTURA
# ===================================================
controles <- data.frame(
control = c(
"48 observaciones",
"24 provincias",
"24 provincias en 2024",
"24 provincias en 2025",
"Sin duplicados provincia-anio",
"Poblaciones positivas",
"Sin valores faltantes",
"Codigos provinciales completos"
),
correcto = c(
nrow(poblacion) == 48,
length(unique(
poblacion$dpa_provin
)) == 24,
sum(poblacion$anio == 2024) == 24,
sum(poblacion$anio == 2025) == 24,
!anyDuplicated(
poblacion[, c("dpa_provin", "anio")]
),
all(
is.finite(poblacion$poblacion) &
poblacion$poblacion > 0
),
!anyNA(poblacion),
all(vapply(
c(2024, 2025),
function(a) {
setequal(
poblacion$dpa_provin[
poblacion$anio == a
],
sprintf("%02d", 1:24)
)
},
logical(1)
))
)
)
cat("\n===== CONTROLES DE COBERTURA =====\n")
print(controles, row.names = FALSE)
stopifnot(all(controles$correcto))
write.csv(
controles,
file.path(carpeta, "controles_poblacion_34a.csv"),
row.names = FALSE
)
# ===================================================
# 3. POBLACION NACIONAL
# ===================================================
nacional <- aggregate(
poblacion ~ anio,
data = poblacion,
FUN = sum
)
cat("\n===== SUMA DE POBLACIONES PROVINCIALES =====\n")
print(nacional, row.names = FALSE)
# ===================================================
# 4. VARIACION POBLACIONAL
# ===================================================
p2024 <- poblacion[
poblacion$anio == 2024,
]
p2025 <- poblacion[
poblacion$anio == 2025,
]
comparacion <- merge(
p2024[, c(
"dpa_provin",
"provincia",
"poblacion"
)],
p2025[, c(
"dpa_provin",
"poblacion"
)],
by = "dpa_provin",
suffixes = c("_2024", "_2025")
)
comparacion$variacion_absoluta <- (
comparacion$poblacion_2025 -
comparacion$poblacion_2024
)
comparacion$crecimiento_porcentual <- (
comparacion$poblacion_2025 /
comparacion$poblacion_2024 - 1
) * 100
cat("\n===== VARIACION PROVINCIAL 2024-2025 =====\n")
print(comparacion, row.names = FALSE)
write.csv(
comparacion,
file.path(carpeta, "variacion_poblacional_34a.csv"),
row.names = FALSE
)
# ===================================================
# 5. CONTRASTE CON CIFRAS PUBLICADAS
# ===================================================
referencia <- data.frame(
dpa_provin = c("09", "17", "13"),
anio = c(2024, 2024, 2024),
poblacion_oficial = c(
4739771,
3272265,
1699434
)
)
contraste <- merge(
poblacion,
referencia,
by = c("dpa_provin", "anio")
)
contraste$diferencia <- (
contraste$poblacion -
contraste$poblacion_oficial
)
contraste$coincide <- (
contraste$diferencia == 0
)
cat("\n===== CONTRASTE CON PORTAL OFICIAL =====\n")
print(contraste, row.names = FALSE)
write.csv(
contraste,
file.path(carpeta, "contraste_parcial_inec_34a.csv"),
row.names = FALSE
)
# ===================================================
# 6. DESCARGAR TABULADO OFICIAL
# ===================================================
url <- paste0(
"https://www.ecuadorencifras.gob.ec/",
"documentos/web-inec/",
"Poblacion_y_Demografia/",
"Proyecciones_Poblacionales/",
"censo_2022/revision_2024_areas/",
"Tabulados_Estimacion_Proyeccion_v2.xlsx"
)
carpeta_inec <- "documentacion/fuentes_oficiales"
dir.create(
carpeta_inec,
recursive = TRUE,
showWarnings = FALSE
)
excel <- file.path(
carpeta_inec,
"Tabulados_Estimacion_Proyeccion_v2.xlsx"
)
timeout_anterior <- getOption("timeout")
options(timeout = 300)
on.exit(
options(timeout = timeout_anterior),
add = TRUE
)
cat("\n===== DESCARGA DEL TABULADO INEC =====\n")
descarga <- tryCatch({
# Conservar cualquier archivo valido ya descargado
if (!file.exists(excel)) {
temporal <- tempfile(
fileext = ".xlsx"
)
estado <- download.file(
url,
destfile = temporal,
mode = "wb",
method = "libcurl"
)
stopifnot(estado == 0)
# Verificar que realmente sea un Excel
readxl::excel_sheets(temporal)
stopifnot(file.copy(
temporal,
excel,
overwrite = FALSE
))
unlink(temporal)
}
hojas <- readxl::excel_sheets(excel)
TRUE
}, error = function(e) {
cat(
"No se pudo obtener un Excel valido:",
conditionMessage(e),
"\n"
)
FALSE
})
# ===================================================
# 7. INVENTARIO DEL EXCEL OFICIAL
# ===================================================
if (descarga) {
cat("\n===== ARCHIVO OFICIAL DISPONIBLE =====\n")
cat(
"Tamano MB:",
round(file.info(excel)$size / 1024^2, 2),
"\n"
)
cat(
"MD5:",
unname(tools::md5sum(excel)),
"\n"
)
hojas <- readxl::excel_sheets(excel)
inventario <- data.frame(
numero = seq_along(hojas),
hoja = hojas
)
cat("\n===== HOJAS DEL TABULADO =====\n")
print(inventario, row.names = FALSE)
write.csv(
inventario,
file.path(
carpeta,
"hojas_tabulado_inec_34a.csv"
),
row.names = FALSE
)
# Mostrar encabezados y primeras filas
# para localizar el tabulado provincial.
cat("\n===== ENCABEZADOS DE LAS HOJAS =====\n")
for (h in hojas) {
cat("\n------------------------------------\n")
cat("HOJA:", h, "\n")
cat("------------------------------------\n")
muestra <- readxl::read_excel(
excel,
sheet = h,
range = "A1:L18",
col_names = FALSE,
col_types = "text",
.name_repair = "minimal"
)
for (i in seq_len(nrow(muestra))) {
valores <- unlist(
muestra[i, ],
use.names = FALSE
)
valores <- valores[
!is.na(valores) & valores != ""
]
if (length(valores) > 0) {
cat(
i, ": ",
paste(
substr(valores, 1, 160),
collapse = " | "
),
"\n",
sep = ""
)
}
}
}
evidencia <- data.frame(
fuente = "INEC",
archivo = excel,
url = url,
fecha_descarga_o_consulta = as.character(Sys.Date()),
md5 = unname(tools::md5sum(excel)),
hojas = length(hojas)
)
write.csv(
evidencia,
file.path(
carpeta,
"fuente_oficial_poblacion_34a.csv"
),
row.names = FALSE
)
}
# ===================================================
# 8. PROTEGER ARCHIVOS ORIGINALES
# ===================================================
intacto <- identical(
md5_original,
tools::md5sum(archivo)
)
stopifnot(intacto)
# ===================================================
# 9. RESUMEN
# ===================================================
cat("\n===== RESUMEN FINAL =====\n")
cat("Controles estructurales:",
sum(controles$correcto),
"de", nrow(controles), "\n")
cat("Cifras provinciales contrastadas:",
sum(contraste$coincide),
"de", nrow(referencia), "\n")
cat("Excel oficial disponible:",
descarga, "\n")
cat("Archivo original intacto:",
intacto, "\n")
cat("\n====================================\n")
cat("AUDITORIA POBLACIONAL 34A TERMINADA\n")
cat("====================================\n")
cat("Contraste completo de 48 cifras pendiente.\n")
cat("No se modificaron las bases originales.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
