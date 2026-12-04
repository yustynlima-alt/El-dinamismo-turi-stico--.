# =====================================================
# ISSUE #1
# 36C. VALIDACION DE IDENTIFICADORES DE ALOJAMIENTO
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
archivo <- paste0(
"datos/originales/MINTUR/",
"1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx"
)
ruta_turismo <- "datos/procesados/turismo_indice_provincial.rds"
protegidos <- c(
archivo,
ruta_turismo,
"renv.lock",
"datos/procesados/base_modelos_ocupados.rds",
"datos/procesados/base_modelos_diseno.rds",
list.files(
"resultados/tablas/finales",
pattern = "\\.csv$",
full.names = TRUE
)
)
stopifnot(all(file.exists(protegidos)))
md5_original <- tools::md5sum(protegidos)
cat("\n====================================\n")
cat("36C. VALIDACION DE ALOJAMIENTOS\n")
cat("====================================\n")
# ===================================================
# 1. RECUPERAR CONTROLES ANTERIORES
# ===================================================
anteriores <- read.csv(
file.path(carpeta, "controles_36b.csv")
)
stopifnot(
nrow(anteriores) == 12,
sum(anteriores$correcto) == 11
)
turismo <- readRDS(ruta_turismo)
# ===================================================
# 2. REVISAR DEFINICION ORIGINAL DEL IDENTIFICADOR
# ===================================================
codigo06 <- readLines(
"scripts/06_reconstruccion_base.R",
encoding = "UTF-8",
warn = FALSE
)
cat("\n===== DEFINICION DEL IDENTIFICADOR =====\n")
lineas <- 150:225
cat(
paste0(lineas, ": ", codigo06[lineas]),
sep = "\n"
)
cat("\n===== AGREGACION PROVINCIAL ORIGINAL =====\n")
lineas <- 425:488
cat(
paste0(lineas, ": ", codigo06[lineas]),
sep = "\n"
)
# Revisar formula del indicador alternativo
codigo07 <- readLines(
"scripts/07_indice_turistico.R",
encoding = "UTF-8",
warn = FALSE
)
coincidencias <- grep(
"intensidad_alojamiento_id\\s*=|indice_alojamiento_id\\s*=",
codigo07,
perl = TRUE
)
lineas <- sort(unique(unlist(
lapply(coincidencias, function(i) {
seq(
max(1, i - 3),
min(length(codigo07), i + 8)
)
})
)))
cat("\n===== FORMULAS DEL SCRIPT 07 =====\n")
cat(
paste0(lineas, ": ", codigo07[lineas]),
sep = "\n"
)
# ===================================================
# 3. LEER CATASTRO ORIGINAL
# ===================================================
catastro <- janitor::clean_names(
readxl::read_excel(
archivo,
sheet = "Hoja1",
col_types = "text"
)
)
stopifnot(nrow(catastro) == 30051)
normalizar <- function(x) {
x <- iconv(
as.character(x),
from = "",
to = "ASCII//TRANSLIT"
)
x <- toupper(trimws(x))
gsub("[[:space:]]+", " ", x)
}
limpiar_id <- function(x) {
x <- trimws(as.character(x))
x[!is.na(x) & x == ""] <- NA_character_
x
}
contar_distintos <- function(x) {
length(unique(x[!is.na(x)]))
}
# ===================================================
# 4. CONSTRUIR IDENTIFICADORES ALTERNATIVOS
# ===================================================
catastro$provincia_limpia <- normalizar(
catastro$provincia
)
catastro$estado <- normalizar(
catastro$estado_registro_del_establecimiento
)
catastro$actividad <- normalizar(
catastro$actividad_modalidad
)
catastro$registro <- limpiar_id(
catastro$numero_de_registro
)
catastro$ruc_limpio <- limpiar_id(
catastro$ruc
)
catastro$codigo_limpio <- limpiar_id(
catastro$codigo_de_establecimiento_ruc
)
id_valido <- (
!is.na(catastro$ruc_limpio) &
!is.na(catastro$codigo_limpio)
)
catastro$id_establecimiento <- NA_character_
catastro$id_establecimiento[id_valido] <- paste(
catastro$ruc_limpio[id_valido],
catastro$codigo_limpio[id_valido],
sep = "|"
)
ratificado <- catastro$estado %in% "RATIFICADO"
alojamiento <- catastro$actividad %in% "ALOJAMIENTO"
seleccion <- ratificado & alojamiento
cat("\n===== COBERTURA DE IDENTIFICADORES =====\n")
cat("Registros ratificados:",
sum(ratificado), "\n")
cat("Alojamiento ratificado:",
sum(seleccion), "\n")
cat("Alojamientos sin RUC o codigo:",
sum(seleccion & !id_valido), "\n")
cat("Registros turisticos distintos de alojamiento:",
contar_distintos(
catastro$registro[seleccion]
), "\n")
cat("Combinaciones RUC + codigo de alojamiento:",
contar_distintos(
catastro$id_establecimiento[seleccion]
), "\n")
# ===================================================
# 5. COMPARACION PROVINCIAL
# ===================================================
turismo$clave_36c <- normalizar(
turismo$provincia
)
provincias <- split(
seq_len(nrow(catastro)),
catastro$provincia_limpia
)
stopifnot(
length(provincias) == 24,
!anyNA(turismo$clave_36c),
!anyDuplicated(turismo$clave_36c),
setequal(
names(provincias),
turismo$clave_36c
)
)
auditoria <- do.call(
rbind,
lapply(names(provincias), function(p) {
i <- provincias[[p]]
ir <- i[ratificado[i]]
ia <- i[seleccion[i]]
data.frame(
clave = p,
alojamiento_filas = length(ia),
alojamiento_numero_registro =
contar_distintos(
catastro$registro[ia]
),
alojamiento_ruc_codigo =
contar_distintos(
catastro$id_establecimiento[ia]
),
oferta_ruc_codigo =
contar_distintos(
catastro$id_establecimiento[ir]
),
alojamiento_id_faltante =
sum(!id_valido[ia])
)
})
)
posicion <- match(
turismo$clave_36c,
auditoria$clave
)
stopifnot(!anyNA(posicion))
auditoria <- auditoria[posicion, ]
revision <- data.frame(
provincia = turismo$provincia,
alojamiento_modelo =
turismo$alojamiento_id_ratificado,
alojamiento_por_registro =
auditoria$alojamiento_numero_registro,
alojamiento_por_ruc_codigo =
auditoria$alojamiento_ruc_codigo,
alojamiento_filas =
auditoria$alojamiento_filas,
alojamiento_filas_modelo =
turismo$alojamiento_ratificado,
oferta_ruc_codigo =
auditoria$oferta_ruc_codigo,
oferta_ruc_codigo_modelo =
turismo$establecimientos_id_ratificado,
alojamiento_id_faltante =
auditoria$alojamiento_id_faltante
)
revision$diferencia_registro <- (
revision$alojamiento_modelo -
revision$alojamiento_por_registro
)
revision$diferencia_ruc_codigo <- (
revision$alojamiento_modelo -
revision$alojamiento_por_ruc_codigo
)
cat("\n===== COMPARACION DE LAS 24 PROVINCIAS =====\n")
print(revision, row.names = FALSE)
cat("\n===== PROVINCIAS CON DIFERENCIAS =====\n")
print(
revision[
revision$diferencia_registro != 0 |
revision$diferencia_ruc_codigo != 0,
],
row.names = FALSE
)
# ===================================================
# 6. RECALCULAR INDICADOR ALTERNATIVO
# ===================================================
intensidad <- (
revision$alojamiento_por_ruc_codigo /
turismo$poblacion_2024
) * 10000
stopifnot(
all(is.finite(intensidad)),
all(intensidad > 0)
)
indice <- as.numeric(
scale(log(intensidad))
)
revision$intensidad_recalculada <- intensidad
revision$intensidad_modelo <-
turismo$intensidad_alojamiento_id
revision$indice_recalculado <- indice
revision$indice_modelo <-
turismo$indice_alojamiento_id
revision$intensidad_coincide <- (
abs(
revision$intensidad_recalculada -
revision$intensidad_modelo
) < 1e-8
)
revision$indice_coincide <- (
abs(
revision$indice_recalculado -
revision$indice_modelo
) < 1e-8
)
# ===================================================
# 7. CONTROLES COMPLEMENTARIOS
# ===================================================
intactos <- identical(
md5_original,
tools::md5sum(protegidos)
)
controles <- data.frame(
control = c(
"24 provincias emparejadas",
"5158 filas de alojamiento ratificado",
"24 conteos de alojamiento ratificado",
"24 conteos alojamiento RUC + codigo",
"24 conteos oferta RUC + codigo",
"24 intensidades alternativas concordantes",
"24 indices alternativos concordantes",
"Archivos protegidos intactos"
),
correcto = c(
nrow(revision) == 24,
sum(seleccion) == 5158,
isTRUE(all(
revision$alojamiento_filas ==
revision$alojamiento_filas_modelo
)),
isTRUE(all(
revision$diferencia_ruc_codigo == 0
)),
isTRUE(all(
revision$oferta_ruc_codigo ==
revision$oferta_ruc_codigo_modelo
)),
isTRUE(all(
revision$intensidad_coincide
)),
isTRUE(all(
revision$indice_coincide
)),
intactos
)
)
# ===================================================
# 8. GUARDAR EVIDENCIAS SIN ALTERAR EL PASO 36B
# ===================================================
write.csv(
revision,
file.path(
carpeta,
"contraste_alojamiento_36c.csv"
),
row.names = FALSE,
fileEncoding = "UTF-8"
)
write.csv(
controles,
file.path(
carpeta,
"controles_36c.csv"
),
row.names = FALSE
)
# ===================================================
# 9. RESUMEN FINAL
# ===================================================
cat("\n===== CONTROLES COMPLEMENTARIOS =====\n")
print(controles, row.names = FALSE)
cat("\nConcordancia por numero de registro:",
sum(revision$diferencia_registro == 0),
"de 24\n")
cat("Concordancia por RUC + codigo:",
sum(revision$diferencia_ruc_codigo == 0),
"de 24\n")
cat("Indices alternativos concordantes:",
sum(revision$indice_coincide),
"de 24\n")
cat("Controles correctos:",
sum(controles$correcto),
"de", nrow(controles), "\n")
cat("Archivos protegidos intactos:",
intactos, "\n")
cat("\n====================================\n")
if (all(controles$correcto)) {
cat("CONCORDANCIA NUMERICA 36C CORRECTA\n")
cat("Pendiente confirmar definicion del script 06.\n")
} else {
cat("VALIDACION 36C REQUIERE REVISION\n")
}
cat("====================================\n")
cat("No se modificaron las bases.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
