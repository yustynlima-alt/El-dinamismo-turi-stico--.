# =====================================================
# ISSUE #1
# 35B. VALIDACION DEFINITIVA DE BASES ECONOMETRICAS
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
ruta <- "datos/procesados"
archivos <- file.path(ruta, c(
"base_laboral_reconstruida.rds",
"base_diseno_completa.rds",
"base_integrada_ocupados.rds",
"base_integrada_diseno.rds",
"base_modelos_ocupados.rds",
"base_modelos_diseno.rds",
"turismo_indice_provincial.rds"
))
protegidos <- c(
archivos,
"renv.lock",
list.files(
"resultados/tablas/finales",
pattern = "\\.csv$",
full.names = TRUE
)
)
stopifnot(all(file.exists(protegidos)))
md5_original <- tools::md5sum(protegidos)
cat("\n====================================\n")
cat("35B. VALIDACION DE BASES ECONOMETRICAS\n")
cat("====================================\n")
# ===================================================
# 1. FUNCIONES AUXILIARES
# ===================================================
numero <- function(x) {
if (inherits(x, "haven_labelled")) {
x <- haven::zap_labels(x)
}
if (is.factor(x)) {
x <- as.character(x)
}
as.numeric(x)
}
iguales <- function(x, y) {
if (inherits(x, "haven_labelled")) {
x <- haven::zap_labels(x)
}
if (inherits(y, "haven_labelled")) {
y <- haven::zap_labels(y)
}
if (is.factor(x)) x <- as.character(x)
if (is.factor(y)) y <- as.character(y)
isTRUE(all.equal(
x, y,
tolerance = 1e-10,
check.attributes = FALSE
))
}
id_valido <- function(x) {
x <- as.character(x)
!anyNA(x) &&
all(trimws(x) != "") &&
!anyDuplicated(x)
}
controles <- data.frame(
control = character(),
correcto = logical()
)
agregar <- function(nombre, resultado) {
controles <<- rbind(
controles,
data.frame(
control = nombre,
correcto = isTRUE(resultado)
)
)
}
# ===================================================
# 2. VALIDAR UNIONES INDIVIDUALES
# ===================================================
variables <- c(
"calidad_empleo",
"clave_provincia",
"condact",
"mujer",
"edad",
"urbano",
"educacion",
"fexp",
"estrato",
"upm",
"periodo",
"mes"
)
verificar_union <- function(origen, destino) {
cat("\n===== VALIDACION DE UNION =====\n")
cat("Origen:", basename(origen), "\n")
cat("Destino:", basename(destino), "\n")
a <- readRDS(origen)
b <- readRDS(destino)
nombre <- basename(destino)
stopifnot(
"id_persona" %in% names(a),
"id_persona" %in% names(b)
)
agregar(
paste(nombre, "identificadores validos"),
id_valido(a$id_persona) &&
id_valido(b$id_persona)
)
agregar(
paste(nombre, "igual numero de filas"),
nrow(a) == nrow(b)
)
posicion <- match(
as.character(b$id_persona),
as.character(a$id_persona)
)
agregar(
paste(nombre, "correspondencia de identificadores"),
!anyNA(posicion) &&
setequal(
as.character(a$id_persona),
as.character(b$id_persona)
)
)
revision <- data.frame(
origen = basename(origen),
destino = nombre,
variable = variables,
disponible = FALSE,
coincide = FALSE
)
for (i in seq_along(variables)) {
v <- variables[i]
disponible <- (
v %in% names(a) &&
v %in% names(b)
)
revision$disponible[i] <- disponible
if (disponible && !anyNA(posicion)) {
revision$coincide[i] <- iguales(
a[[v]][posicion],
b[[v]]
)
}
}
agregar(
paste(nombre, "variables individuales conservadas"),
all(revision$disponible) &&
all(revision$coincide)
)
print(revision[, c(
"variable", "disponible", "coincide"
)], row.names = FALSE)
revision
}
uniones <- do.call(rbind, list(
verificar_union(
archivos[1], archivos[3]
),
verificar_union(
archivos[2], archivos[4]
),
verificar_union(
archivos[3], archivos[5]
),
verificar_union(
archivos[4], archivos[6]
)
))
gc()
write.csv(
uniones,
file.path(carpeta, "validacion_uniones_35b.csv"),
row.names = FALSE
)
# ===================================================
# 3. VALIDAR TABLA TURISTICA PROVINCIAL
# ===================================================
turismo <- readRDS(archivos[7])
stopifnot(all(c(
"clave_provincia",
"registros_id_ratificado",
"poblacion_2024",
"intensidad_turistica",
"indice_turistico"
) %in% names(turismo)))
agregar(
"Tabla turistica con 24 provincias",
nrow(turismo) == 24
)
agregar(
"Clave provincial unica",
id_valido(turismo$clave_provincia)
)
agregar(
"Total ratificados distintos: 29318",
sum(turismo$registros_id_ratificado) == 29318
)
agregar(
"Poblacion 2024: 17966573",
sum(turismo$poblacion_2024) == 17966573
)
# Recalcular indicador sin modificar la base
intensidad <- (
turismo$registros_id_ratificado /
turismo$poblacion_2024
) * 10000
indice <- as.numeric(
scale(log(intensidad))
)
agregar(
"Formula de intensidad turistica",
iguales(
intensidad,
turismo$intensidad_turistica
)
)
agregar(
"Estandarizacion del indice turistico",
iguales(
indice,
turismo$indice_turistico
)
)
# ===================================================
# 4. VERIFICAR BASES UTILIZADAS EN LOS MODELOS
# ===================================================
validar_modelos <- function(archivo, filas_esperadas) {
base <- readRDS(archivo)
nombre <- basename(archivo)
cat("\n====================================\n")
cat("BASE:", nombre, "\n")
cat("====================================\n")
requeridas <- c(
"id_persona",
"condact",
"edad",
"calidad_empleo",
"fexp",
"clave_provincia",
"intensidad_turistica",
"indice_turistico"
)
stopifnot(all(requeridas %in% names(base)))
condicion <- numero(base$condact)
edad <- numero(base$edad)
y <- numero(base$calidad_empleo)
peso <- numero(base$fexp)
dominio <- (
condicion %in% 1:6 &
!is.na(edad) &
edad >= 15
)
esperado <- as.integer(
condicion[dominio] == 1
)
errores <- sum(
is.na(y[dominio]) |
y[dominio] != esperado
)
pesos_validos <- all(
is.finite(peso[dominio]) &
peso[dominio] > 0
)
porcentaje <- 100 * weighted.mean(
y[dominio],
peso[dominio]
)
cat("Filas:", nrow(base), "\n")
cat("Columnas:", ncol(base), "\n")
cat("Ocupados:", sum(dominio), "\n")
cat("Empleo adecuado:", sum(y[dominio] == 1), "\n")
cat("Otras ocupaciones:", sum(y[dominio] == 0), "\n")
cat("Errores de codificacion:", errores, "\n")
cat("Empleo adecuado ponderado:",
porcentaje, "%\n")
agregar(
paste(nombre, "filas esperadas"),
nrow(base) == filas_esperadas
)
agregar(
paste(nombre, "dominio de ocupados"),
sum(dominio) == 161906
)
agregar(
paste(nombre, "codificacion laboral correcta"),
errores == 0
)
agregar(
paste(nombre, "70722 ocupados adecuados"),
sum(y[dominio] == 1) == 70722
)
agregar(
paste(nombre, "91184 otras ocupaciones"),
sum(y[dominio] == 0) == 91184
)
agregar(
paste(nombre, "fuera del dominio sin resultado"),
all(is.na(y[!dominio]))
)
agregar(
paste(nombre, "factores de expansion validos"),
pesos_validos
)
agregar(
paste(nombre, "porcentaje ponderado concordante"),
abs(porcentaje - 38.504515) < 0.00001
)
if ("dominio_ocupados" %in% names(base)) {
agregar(
paste(nombre, "indicador de dominio correcto"),
iguales(
as.logical(base$dominio_ocupados),
dominio
)
)
}
# ===============================================
# 5. VALIDAR ASIGNACION PROVINCIAL DEL INDICE
# ===============================================
posicion <- match(
as.character(base$clave_provincia),
as.character(turismo$clave_provincia)
)
agregar(
paste(nombre, "sin provincias sin correspondencia"),
!anyNA(posicion)
)
agregar(
paste(nombre, "cobertura de 24 provincias"),
length(unique(base$clave_provincia)) == 24
)
agregar(
paste(nombre, "intensidad provincial correcta"),
!anyNA(posicion) &&
iguales(
base$intensidad_turistica,
turismo$intensidad_turistica[posicion]
)
)
agregar(
paste(nombre, "indice provincial correcto"),
!anyNA(posicion) &&
iguales(
base$indice_turistico,
turismo$indice_turistico[posicion]
)
)
agregar(
paste(nombre, "sin indice turistico faltante"),
all(is.finite(base$indice_turistico))
)
cat("\n===== VARIABLES DISPONIBLES =====\n")
print(names(base))
diccionario <- data.frame(
archivo = nombre,
variable = names(base),
tipo = vapply(
base,
function(x) paste(class(x), collapse = "/"),
character(1)
),
faltantes_totales = vapply(
base,
function(x) sum(is.na(x)),
numeric(1)
),
faltantes_ocupados = vapply(
base,
function(x) sum(is.na(x[dominio])),
numeric(1)
)
)
resumen <- data.frame(
archivo = nombre,
filas = nrow(base),
columnas = ncol(base),
ocupados = sum(dominio),
adecuado = sum(y[dominio] == 1),
otras_ocupaciones = sum(y[dominio] == 0),
errores_codificacion = errores,
suma_fexp = sum(peso[dominio]),
adecuado_ponderado = porcentaje,
provincias = length(unique(base$clave_provincia))
)
list(
resumen = resumen,
diccionario = diccionario
)
}
resultado_ocupados <- validar_modelos(
archivos[5], 161906
)
gc()
resultado_diseno <- validar_modelos(
archivos[6], 334786
)
gc()
# ===================================================
# 6. GUARDAR EVIDENCIA
# ===================================================
resumen <- rbind(
resultado_ocupados$resumen,
resultado_diseno$resumen
)
diccionario <- rbind(
resultado_ocupados$diccionario,
resultado_diseno$diccionario
)
write.csv(
resumen,
file.path(carpeta, "bases_econometricas_35b.csv"),
row.names = FALSE
)
write.csv(
diccionario,
file.path(carpeta, "diccionario_modelos_35b.csv"),
row.names = FALSE
)
# ===================================================
# 7. PROTEGER RESULTADOS EXISTENTES
# ===================================================
intactos <- identical(
md5_original,
tools::md5sum(protegidos)
)
agregar(
"Bases, tablas finales y lockfile intactos",
intactos
)
write.csv(
controles,
file.path(carpeta, "controles_35b.csv"),
row.names = FALSE
)
# ===================================================
# 8. DOCUMENTAR TRAZABILIDAD
# ===================================================
if (all(controles$correcto)) {
documento <- c(
"# Validacion de las bases econometricas",
"",
paste("Fecha:", Sys.Date()),
"",
"## Secuencia de reconstruccion",
"",
"1. ENEMDU anual 2025: microdatos individuales.",
"2. Script 05: variables laborales y diseno muestral.",
"3. Script 05b: auditoria migratoria complementaria.",
"4. Script 06: integracion mediante clave provincial.",
"5. Script 07: poblacion e intensidad turistica.",
"6. Script 08: diseno muestral complejo.",
"7. Scripts 09 a 12: resultados econometricos.",
"",
"## Validacion individual",
"",
"- 161906 registros ocupados.",
"- 70722 registros con empleo adecuado.",
"- 91184 registros de otras ocupaciones.",
"- Cero errores de codificacion.",
"- Identificadores conservados.",
"- Variables individuales conservadas.",
"",
"## Validacion territorial",
"",
"- 24 provincias.",
"- Clave provincial unica en la tabla turistica.",
"- Asignacion individual del indicador comprobada.",
"- Sin multiplicacion de observaciones.",
"",
"## Alcance",
"",
"La base provisional no tiene identificadores",
"individuales ni condact. Su equivalencia se",
"comprobo de forma agregada, no persona por persona.",
"",
"El indicador turistico mide oferta registrada,",
"no demanda efectiva ni efectos causales.",
"",
"Los archivos originales y las estimaciones",
"existentes no fueron modificados."
)
writeLines(
enc2utf8(documento),
"documentacion/validacion_bases_35b.md",
useBytes = TRUE
)
}
# ===================================================
# 9. RESUMEN FINAL
# ===================================================
cat("\n===== BASES ECONOMETRICAS =====\n")
print(resumen, row.names = FALSE)
cat("\n===== CONTROLES DEFINITIVOS =====\n")
print(controles, row.names = FALSE)
cat("\n===== CONTROLES NO SUPERADOS =====\n")
print(
controles[!controles$correcto, ],
row.names = FALSE
)
cat("\nControles correctos:",
sum(controles$correcto),
"de", nrow(controles), "\n")
cat("Archivos protegidos intactos:",
intactos, "\n")
cat("\n====================================\n")
if (all(controles$correcto)) {
cat("VALIDACION DE BASES 35B CORRECTA\n")
} else {
cat("VALIDACION REQUIERE REVISION\n")
}
cat("====================================\n")
cat("No se modificaron las bases procesadas.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
