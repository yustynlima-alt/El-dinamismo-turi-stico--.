# =====================================================
# ISSUE #1
# 33A. AUDITORIA DEL CATASTRO TURISTICO
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
archivo <- paste0(
"datos/originales/MINTUR/",
"1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx"
)
carpeta <- "resultados/auditoria"
stopifnot(file.exists(archivo))
md5_original <- tools::md5sum(archivo)
cat("\n====================================\n")
cat("33A. AUDITORIA DEL CATASTRO TURISTICO\n")
cat("====================================\n")
# ===================================================
# 1. METADATOS OFICIALES
# ===================================================
metadatos <- data.frame(
atributo = c(
"Institucion",
"Nombre del recurso",
"Fecha de creacion publicada",
"Fecha de actualizacion publicada",
"Periodo mencionado en descripcion",
"Fecha efectiva de corte",
"Licencia declarada",
"Fuente oficial",
"MD5 archivo local"
),
valor = c(
"Ministerio de Turismo",
basename(archivo),
"2025-02-17",
"2025-02-17",
"2024",
"Pendiente de confirmacion",
"Creative Commons Attribution",
paste0(
"https://www.datosabiertos.gob.ec/dataset/",
"catastro-turistico-total/resource/",
"d50f12b0-ee90-4539-a256-f30ab59ea88e"
),
unname(md5_original)
)
)
print(metadatos, row.names = FALSE)
write.csv(
metadatos,
file.path(carpeta, "metadatos_catastro_33a.csv"),
row.names = FALSE
)
# ===================================================
# 2. IMPORTAR ARCHIVO ORIGINAL
# ===================================================
catastro <- readxl::read_excel(
archivo,
sheet = "Hoja1",
guess_max = 10000
)
catastro <- janitor::clean_names(catastro)
cat("\n===== DIMENSIONES =====\n")
cat("Registros:", nrow(catastro), "\n")
cat("Variables:", ncol(catastro), "\n")
# ===================================================
# 3. DICCIONARIO ESTRUCTURAL
# ===================================================
diccionario <- data.frame(
variable = names(catastro),
tipo = vapply(
catastro,
function(x) paste(class(x), collapse = "/"),
character(1)
),
faltantes = vapply(
catastro,
function(x) sum(is.na(x)),
integer(1)
),
valores_distintos = vapply(
catastro,
function(x) length(unique(x[!is.na(x)])),
integer(1)
)
)
cat("\n===== DICCIONARIO DEL CATASTRO =====\n")
print(diccionario, row.names = FALSE)
write.csv(
diccionario,
file.path(carpeta, "diccionario_catastro_33a.csv"),
row.names = FALSE
)
# ===================================================
# 4. IDENTIFICAR VARIABLES TEMPORALES
# ===================================================
fechas <- names(catastro)[
grepl(
"fecha|date|anio|year|periodo|actualizacion",
names(catastro),
ignore.case = TRUE
) |
vapply(
catastro,
function(x) inherits(x, c("Date", "POSIXt")),
logical(1)
)
]
cat("\n===== VARIABLES TEMPORALES =====\n")
print(fechas)
revision_fechas <- data.frame(
variable = character(),
registros_validos = integer(),
faltantes = integer(),
valor_minimo = character(),
valor_maximo = character()
)
for (v in fechas) {
x <- catastro[[v]]
validos <- x[!is.na(x)]
minimo <- NA_character_
maximo <- NA_character_
if (length(validos) > 0) {
if (inherits(x, c("Date", "POSIXt")) ||
is.numeric(x)) {
minimo <- as.character(min(validos))
maximo <- as.character(max(validos))
}
}
revision_fechas <- rbind(
revision_fechas,
data.frame(
variable = v,
registros_validos = length(validos),
faltantes = sum(is.na(x)),
valor_minimo = minimo,
valor_maximo = maximo
)
)
}
print(revision_fechas, row.names = FALSE)
write.csv(
revision_fechas,
file.path(carpeta, "fechas_catastro_33a.csv"),
row.names = FALSE
)
# ===================================================
# 5. IDENTIFICAR ESTADOS DE REGISTRO
# ===================================================
normalizar <- function(x) {
toupper(trimws(as.character(x)))
}
candidatos_estado <- names(catastro)[
vapply(
catastro,
function(x) {
all(
c("RATIFICADO", "PENDIENTE") %in%
normalizar(x)
)
},
logical(1)
)
]
cat("\n===== VARIABLES DE ESTADO =====\n")
print(candidatos_estado)
ratificados <- NA_integer_
if (length(candidatos_estado) == 1) {
estado <- normalizar(
catastro[[candidatos_estado]]
)
ratificados <- sum(
estado == "RATIFICADO",
na.rm = TRUE
)
tabla_estado <- as.data.frame(
table(estado, useNA = "ifany")
)
names(tabla_estado) <- c(
"estado", "registros"
)
tabla_estado$porcentaje <- (
tabla_estado$registros /
nrow(catastro)
) * 100
print(tabla_estado, row.names = FALSE)
write.csv(
tabla_estado,
file.path(carpeta, "estados_catastro_33a.csv"),
row.names = FALSE
)
}
# ===================================================
# 6. COBERTURA PROVINCIAL
# ===================================================
candidatos_provincia <- names(catastro)[
grepl("provincia|provin", names(catastro))
]
cat("\n===== VARIABLES PROVINCIALES =====\n")
print(candidatos_provincia)
if (length(candidatos_provincia) == 1) {
provincia <- normalizar(
catastro[[candidatos_provincia]]
)
cobertura <- as.data.frame(
table(provincia, useNA = "ifany")
)
names(cobertura) <- c(
"provincia", "registros"
)
cobertura$porcentaje <- (
cobertura$registros /
nrow(catastro)
) * 100
print(cobertura, row.names = FALSE)
write.csv(
cobertura,
file.path(carpeta, "cobertura_catastro_33a.csv"),
row.names = FALSE
)
cat(
"Provincias no vacias:",
length(unique(
provincia[!is.na(provincia) & provincia != ""]
)),
"\n"
)
}
# ===================================================
# 7. IDENTIFICAR VARIABLES DE REGISTRO
# ===================================================
identificadores <- names(catastro)[
grepl(
"registro|ruc|codigo|establecimiento|identificador",
names(catastro)
)
]
cat("\n===== POSIBLES IDENTIFICADORES =====\n")
print(
diccionario[
diccionario$variable %in% identificadores,
],
row.names = FALSE
)
# Mostrar criterios del script de reconstruccion
codigo <- readLines(
"scripts/06_reconstruccion_base.R",
encoding = "UTF-8",
warn = FALSE
)
lineas <- grep(
"ratificado|distinct\\(|duplicated\\(|registro|ruc",
codigo,
ignore.case = TRUE
)
cat("\n===== CRITERIOS DE RECONSTRUCCION =====\n")
cat(
paste0(lineas, ": ", codigo[lineas]),
sep = "\n"
)
# ===================================================
# 8. DUPLICADOS COMPLETOS
# ===================================================
duplicados <- sum(duplicated(catastro))
cat("\n===== DUPLICADOS COMPLETOS =====\n")
cat("Filas identicas adicionales:", duplicados, "\n")
# ===================================================
# 9. COMPARACION CON RESULTADOS ANTERIORES
# ===================================================
controles <- data.frame(
indicador = c(
"Registros originales",
"Registros ratificados"
),
observado = c(
nrow(catastro),
ratificados
),
esperado = c(
30051,
29328
)
)
controles$coincide <- (
controles$observado ==
controles$esperado
)
cat("\n===== COMPARACION HISTORICA =====\n")
print(controles, row.names = FALSE)
write.csv(
controles,
file.path(carpeta, "controles_catastro_33a.csv"),
row.names = FALSE
)
# ===================================================
# 10. PROTEGER LA FUENTE ORIGINAL
# ===================================================
intacto <- identical(
md5_original,
tools::md5sum(archivo)
)
stopifnot(intacto)
cat("\n===== RESUMEN FINAL =====\n")
cat("Registros:", nrow(catastro), "\n")
cat("Ratificados:", ratificados, "\n")
cat("Variables temporales:", length(fechas), "\n")
cat("Duplicados completos:", duplicados, "\n")
cat("Archivo original intacto:", intacto, "\n")
cat("\n====================================\n")
cat("AUDITORIA DEL CATASTRO 33A TERMINADA\n")
cat("====================================\n")
cat("No se modificaron las bases originales.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
