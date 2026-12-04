# =====================================================
# ISSUE #1
# 33B. VALIDACION COMPLEMENTARIA DEL CATASTRO
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
archivo <- paste0(
"datos/originales/MINTUR/",
"1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx"
)
carpeta <- "resultados/auditoria"
md5_original <- tools::md5sum(archivo)
catastro <- janitor::clean_names(
readxl::read_excel(
archivo,
sheet = "Hoja1",
guess_max = 30051
)
)
cat("\n====================================\n")
cat("33B. VALIDACION COMPLEMENTARIA\n")
cat("====================================\n")
# ===================================================
# 1. NORMALIZAR VARIABLES
# ===================================================
normalizar <- function(x) {
x <- as.character(x)
x <- iconv(
x,
from = "",
to = "ASCII//TRANSLIT"
)
x <- toupper(trimws(x))
gsub("[[:space:]]+", " ", x)
}
catastro$estado <- normalizar(
catastro$estado_registro_del_establecimiento
)
catastro$actividad <- normalizar(
catastro$actividad_modalidad
)
catastro$provincia_limpia <- normalizar(
catastro$provincia
)
catastro$registro <- trimws(
as.character(catastro$numero_de_registro)
)
# ===================================================
# 2. IDENTIFICAR ESTADOS REALES
# ===================================================
cat("\n===== ESTADOS ORIGINALES =====\n")
print(table(
catastro$estado_registro_del_establecimiento,
useNA = "ifany"
))
cat("\n===== ESTADOS NORMALIZADOS =====\n")
print(table(
catastro$estado,
useNA = "ifany"
))
ratificados <- catastro$estado %in% "RATIFICADO"
pendientes <- grepl(
"^PENDIENTE",
catastro$estado
)
alojamiento <- catastro$actividad %in% "ALOJAMIENTO"
otros <- !(ratificados | pendientes)
tabla_estados <- data.frame(
estado = c(
"Ratificados",
"Pendientes",
"Otros estados"
),
registros = c(
sum(ratificados),
sum(pendientes),
sum(otros)
)
)
tabla_estados$porcentaje <- (
tabla_estados$registros /
nrow(catastro)
) * 100
print(tabla_estados, row.names = FALSE)
write.csv(
tabla_estados,
file.path(carpeta, "estados_catastro_33b.csv"),
row.names = FALSE
)
# ===================================================
# 3. VALIDAR IDENTIFICADORES
# ===================================================
contar_distintos <- function(x) {
length(unique(
x[!is.na(x) & x != ""]
))
}
resumen <- data.frame(
indicador = c(
"Registros originales",
"Ratificados",
"Pendientes",
"Numeros de registro distintos",
"Registros ratificados distintos",
"Registros alojamiento",
"Alojamiento ratificado",
"Alojamiento ratificado distinto",
"Provincias"
),
observado = c(
nrow(catastro),
sum(ratificados),
sum(pendientes),
contar_distintos(catastro$registro),
contar_distintos(
catastro$registro[ratificados]
),
sum(alojamiento),
sum(alojamiento & ratificados),
contar_distintos(
catastro$registro[
alojamiento & ratificados
]
),
contar_distintos(
catastro$provincia_limpia
)
),
esperado = c(
30051,
29328,
723,
30041,
29318,
5284,
5158,
NA,
24
)
)
resumen$coincide <- (
resumen$observado ==
resumen$esperado
)
cat("\n===== VALIDACION DE REGISTROS =====\n")
print(resumen, row.names = FALSE)
write.csv(
resumen,
file.path(carpeta, "validacion_catastro_33b.csv"),
row.names = FALSE
)
# ===================================================
# 4. AUDITAR FECHAS
# ===================================================
fechas <- as.Date(
catastro$fecha_de_registro,
tz = "UTC"
)
fecha_publicacion <- as.Date("2025-02-17")
fecha_quincena <- as.Date("2025-02-15")
revision_temporal <- data.frame(
indicador = c(
"Fecha minima",
"Fecha maxima",
"Fechas iguales a 1970-01-01",
"Registros anteriores a 1990",
"Registros de 2024",
"Registros de 2025",
"Registros posteriores a primera quincena",
"Registros posteriores a publicacion",
"Fechas faltantes"
),
valor = c(
as.character(min(fechas, na.rm = TRUE)),
as.character(max(fechas, na.rm = TRUE)),
sum(fechas == as.Date("1970-01-01"), na.rm = TRUE),
sum(fechas < as.Date("1990-01-01"), na.rm = TRUE),
sum(format(fechas, "%Y") == "2024", na.rm = TRUE),
sum(format(fechas, "%Y") == "2025", na.rm = TRUE),
sum(fechas > fecha_quincena, na.rm = TRUE),
sum(fechas > fecha_publicacion, na.rm = TRUE),
sum(is.na(fechas))
)
)
cat("\n===== REVISION TEMPORAL =====\n")
print(revision_temporal, row.names = FALSE)
write.csv(
revision_temporal,
file.path(carpeta, "revision_temporal_33b.csv"),
row.names = FALSE
)
por_anio <- as.data.frame(
table(
format(fechas, "%Y"),
useNA = "ifany"
)
)
names(por_anio) <- c("anio", "registros")
cat("\n===== REGISTROS POR ANIO =====\n")
print(por_anio, row.names = FALSE)
write.csv(
por_anio,
file.path(carpeta, "catastro_por_anio_33b.csv"),
row.names = FALSE
)
# ===================================================
# 5. DUPLICADOS Y CONFLICTOS DE IDENTIFICACION
# ===================================================
repetidos <- (
duplicated(catastro$registro) |
duplicated(
catastro$registro,
fromLast = TRUE
)
)
grupos <- split(
catastro[repetidos, ],
catastro$registro[repetidos]
)
duplicados <- data.frame(
indicador = c(
"Filas con registro repetido",
"Identificadores repetidos",
"Registros adicionales por repeticion",
"Conflictos entre provincias",
"Conflictos entre actividades",
"Conflictos entre estados"
),
cantidad = c(
sum(repetidos),
length(grupos),
sum(duplicated(catastro$registro)),
sum(vapply(
grupos,
function(x) {
contar_distintos(x$provincia_limpia) > 1
},
logical(1)
)),
sum(vapply(
grupos,
function(x) {
contar_distintos(x$actividad) > 1
},
logical(1)
)),
sum(vapply(
grupos,
function(x) {
contar_distintos(x$estado) > 1
},
logical(1)
))
)
)
cat("\n===== DUPLICADOS Y CONFLICTOS =====\n")
print(duplicados, row.names = FALSE)
write.csv(
duplicados,
file.path(carpeta, "duplicados_catastro_33b.csv"),
row.names = FALSE
)
# ===================================================
# 6. OFERTA TURISTICA POR PROVINCIA
# ===================================================
provincias <- split(
seq_len(nrow(catastro)),
catastro$provincia_limpia
)
cobertura <- do.call(
rbind,
lapply(names(provincias), function(p) {
i <- provincias[[p]]
data.frame(
provincia = p,
registros_totales = length(i),
ratificados = sum(ratificados[i]),
pendientes = sum(pendientes[i]),
registros_distintos = contar_distintos(
catastro$registro[i]
),
ratificados_distintos = contar_distintos(
catastro$registro[i][ratificados[i]]
),
alojamiento_ratificado_distinto =
contar_distintos(
catastro$registro[i][
ratificados[i] & alojamiento[i]
]
)
)
})
)
cobertura$participacion_ratificados <- (
cobertura$ratificados_distintos /
sum(cobertura$ratificados_distintos)
) * 100
cobertura <- cobertura[
order(
cobertura$ratificados_distintos,
decreasing = TRUE
),
]
cat("\n===== OFERTA TURISTICA PROVINCIAL =====\n")
print(cobertura, row.names = FALSE)
write.csv(
cobertura,
file.path(carpeta, "oferta_provincial_33b.csv"),
row.names = FALSE
)
# ===================================================
# 7. CONTROL DE INTEGRIDAD
# ===================================================
intacto <- identical(
md5_original,
tools::md5sum(archivo)
)
evaluables <- !is.na(resumen$esperado)
correctos <- sum(
resumen$coincide[evaluables],
na.rm = TRUE
)
cat("\n===== RESUMEN FINAL =====\n")
cat("Controles concordantes:",
correctos,
"de", sum(evaluables), "\n")
cat("Provincias:", nrow(cobertura), "\n")
cat("Ratificados distintos:",
sum(cobertura$ratificados_distintos), "\n")
cat("Archivo original intacto:",
intacto, "\n")
cat("\n====================================\n")
if (
all(resumen$coincide[evaluables]) &&
intacto
) {
cat("VALIDACION ESTRUCTURAL 33B CORRECTA\n")
} else {
cat("VALIDACION REQUIERE REVISION\n")
}
cat("====================================\n")
cat("No se modificaron las bases originales.\n")
cat("No se ejecutaron modelos econometricos.\n")
cat("Fecha efectiva de corte: pendiente de confirmacion.\n")
})()
