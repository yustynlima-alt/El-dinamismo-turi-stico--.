# =====================================================
# ISSUE #1
# 36B. VALIDACION DEFINITIVA DEL INDICADOR TURISTICO
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
carpeta <- "resultados/auditoria"
archivo <- "datos/procesados/turismo_indice_provincial.rds"
protegidos <- c(
archivo,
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
cat("36B. VALIDACION DEL INDICADOR TURISTICO\n")
cat("====================================\n")
# ===================================================
# 1. RECUPERAR FUENTES VALIDADAS
# ===================================================
controles_35b <- read.csv(
file.path(carpeta, "controles_35b.csv")
)
stopifnot(
nrow(controles_35b) == 50,
all(controles_35b$correcto)
)
turismo <- readRDS(archivo)
catastro <- read.csv(
file.path(carpeta, "oferta_provincial_33b.csv"),
stringsAsFactors = FALSE
)
poblacion <- read.csv(
file.path(carpeta, "contraste_completo_inec_34b.csv"),
stringsAsFactors = FALSE,
fileEncoding = "UTF-8"
)
stopifnot(
nrow(turismo) == 24,
nrow(catastro) == 24,
nrow(poblacion) == 48,
all(poblacion$coincide)
)
# ===================================================
# 2. NORMALIZAR NOMBRES PROVINCIALES
# ===================================================
normalizar <- function(x) {
x <- iconv(
as.character(x),
from = "",
to = "ASCII//TRANSLIT"
)
x <- toupper(trimws(x))
gsub("[[:space:]]+", " ", x)
}
turismo$clave_36 <- normalizar(turismo$provincia)
catastro$clave_36 <- normalizar(catastro$provincia)
poblacion$clave_36 <- normalizar(poblacion$provincia)
p2024 <- poblacion[poblacion$anio == 2024, ]
p2025 <- poblacion[poblacion$anio == 2025, ]
stopifnot(
!anyNA(turismo$clave_36),
!anyDuplicated(turismo$clave_36),
!anyDuplicated(catastro$clave_36),
!anyDuplicated(p2024$clave_36),
!anyDuplicated(p2025$clave_36),
setequal(turismo$clave_36, catastro$clave_36),
setequal(turismo$clave_36, p2024$clave_36),
setequal(turismo$clave_36, p2025$clave_36)
)
ic <- match(turismo$clave_36, catastro$clave_36)
ip24 <- match(turismo$clave_36, p2024$clave_36)
ip25 <- match(turismo$clave_36, p2025$clave_36)
stopifnot(
!anyNA(ic),
!anyNA(ip24),
!anyNA(ip25)
)
# ===================================================
# 3. CONTRASTAR NUMERADOR Y DENOMINADOR
# ===================================================
comparacion <- data.frame(
provincia = turismo$provincia,
registros_modelo =
turismo$registros_id_ratificado,
registros_auditados =
catastro$ratificados_distintos[ic],
poblacion_modelo_2024 =
turismo$poblacion_2024,
poblacion_oficial_2024 =
p2024$poblacion_oficial[ip24],
poblacion_modelo_2025 =
turismo$poblacion_2025,
poblacion_oficial_2025 =
p2025$poblacion_oficial[ip25]
)
comparacion$registros_coinciden <- (
comparacion$registros_modelo ==
comparacion$registros_auditados
)
comparacion$poblacion_2024_coincide <- (
comparacion$poblacion_modelo_2024 ==
comparacion$poblacion_oficial_2024
)
comparacion$poblacion_2025_coincide <- (
comparacion$poblacion_modelo_2025 ==
comparacion$poblacion_oficial_2025
)
cat("\n===== CONTRASTE PROVINCIAL =====\n")
print(comparacion, row.names = FALSE)
# ===================================================
# 4. RECALCULAR INDICADOR DESDE FUENTES AUDITADAS
# ===================================================
comparacion$intensidad_recalculada <- (
comparacion$registros_auditados /
comparacion$poblacion_oficial_2024
) * 10000
stopifnot(
all(is.finite(comparacion$intensidad_recalculada)),
all(comparacion$intensidad_recalculada > 0)
)
comparacion$indice_recalculado <- as.numeric(
scale(log(comparacion$intensidad_recalculada))
)
comparacion$intensidad_modelo <-
turismo$intensidad_turistica
comparacion$indice_modelo <-
turismo$indice_turistico
comparacion$diferencia_intensidad <- (
comparacion$intensidad_modelo -
comparacion$intensidad_recalculada
)
comparacion$diferencia_indice <- (
comparacion$indice_modelo -
comparacion$indice_recalculado
)
comparacion$intensidad_coincide <- (
abs(comparacion$diferencia_intensidad) < 1e-8
)
comparacion$indice_coincide <- (
abs(comparacion$diferencia_indice) < 1e-8
)
# ===================================================
# 5. VALIDAR OTRAS VARIABLES DEL CATASTRO
# ===================================================
variables_modelo <- c(
"registros_catastro",
"registros_ratificados",
"registros_pendientes",
"registros_id_distinto",
"registros_id_ratificado",
"alojamiento_id_ratificado"
)
variables_auditoria <- c(
"registros_totales",
"ratificados",
"pendientes",
"registros_distintos",
"ratificados_distintos",
"alojamiento_ratificado_distinto"
)
revision_catastro <- data.frame(
variable = variables_modelo,
provincias_concordantes = vapply(
seq_along(variables_modelo),
function(i) {
sum(
turismo[[variables_modelo[i]]] ==
catastro[[variables_auditoria[i]]][ic],
na.rm = TRUE
)
},
numeric(1)
)
)
revision_catastro$correcto <- (
revision_catastro$provincias_concordantes == 24
)
cat("\n===== VARIABLES TURISTICAS CONTRASTADAS =====\n")
print(revision_catastro, row.names = FALSE)
# ===================================================
# 6. ORDENAR PROVINCIAS POR INTENSIDAD
# ===================================================
ranking <- comparacion[, c(
"provincia",
"registros_auditados",
"poblacion_oficial_2024",
"intensidad_recalculada",
"indice_recalculado"
)]
ranking <- ranking[
order(
ranking$intensidad_recalculada,
decreasing = TRUE
),
]
ranking$posicion <- seq_len(nrow(ranking))
cat("\n===== RANKING DE INTENSIDAD TURISTICA =====\n")
print(ranking, row.names = FALSE)
# ===================================================
# 7. COMPARAR ESPECIFICACIONES TURISTICAS
# ===================================================
indices <- c(
"indice_turistico",
"indice_2025",
"indice_ruc_codigo",
"indice_total",
"indice_alojamiento",
"indice_alojamiento_id",
"indice_oferta_absoluta"
)
stopifnot(all(indices %in% names(turismo)))
matriz_indices <- as.data.frame(
turismo[, indices]
)
stopifnot(
all(vapply(
matriz_indices,
function(x) all(is.finite(x)),
logical(1)
))
)
correlacion_pearson <- cor(
matriz_indices,
method = "pearson"
)
correlacion_spearman <- cor(
matriz_indices,
method = "spearman"
)
comparacion_indices <- data.frame(
indicador = indices,
media = vapply(
matriz_indices,
mean,
numeric(1)
),
desviacion = vapply(
matriz_indices,
sd,
numeric(1)
),
pearson_con_principal =
unname(correlacion_pearson[, 1]),
spearman_con_principal =
unname(correlacion_spearman[, 1])
)
cat("\n===== COMPARACION DE INDICADORES =====\n")
print(comparacion_indices, row.names = FALSE)
cat("\n===== CORRELACION PEARSON =====\n")
print(round(correlacion_pearson, 4))
cat("\n===== CORRELACION SPEARMAN =====\n")
print(round(correlacion_spearman, 4))
# ===================================================
# 8. VERIFICAR INFORMACION MIGRATORIA
# ===================================================
migracion <- data.frame(
provincias_totales = nrow(turismo),
provincias_con_datos = sum(
!is.na(turismo$entradas_turismo)
),
provincias_sin_datos = sum(
is.na(turismo$entradas_turismo)
),
entradas_observadas = sum(
turismo$entradas_turismo,
na.rm = TRUE
)
)
cat("\n===== COBERTURA DE INFORMACION MIGRATORIA =====\n")
print(migracion, row.names = FALSE)
# ===================================================
# 9. RECUPERAR PRUEBAS DE ROBUSTEZ EXISTENTES
# ===================================================
robustez <- read.csv(
"resultados/tablas/finales/T08_robustez.csv"
)
cat("\n===== ROBUSTEZ ECONOMETRICA YA CALCULADA =====\n")
print(robustez, row.names = FALSE)
# ===================================================
# 10. CONTROLES DEFINITIVOS
# ===================================================
intactos <- identical(
md5_original,
tools::md5sum(protegidos)
)
controles <- data.frame(
control = c(
"24 provincias emparejadas",
"24 numeradores concordantes",
"24 poblaciones 2024 concordantes",
"24 poblaciones 2025 concordantes",
"24 intensidades concordantes",
"24 indices concordantes",
"144 cifras adicionales del catastro concordantes",
"Media del indice igual a cero",
"Desviacion del indice igual a uno",
"Siete indices estandarizados",
"Total de 29318 registros ratificados distintos",
"Archivos protegidos intactos"
),
correcto = c(
nrow(comparacion) == 24,
isTRUE(all(comparacion$registros_coinciden)),
isTRUE(all(comparacion$poblacion_2024_coincide)),
isTRUE(all(comparacion$poblacion_2025_coincide)),
isTRUE(all(comparacion$intensidad_coincide)),
isTRUE(all(comparacion$indice_coincide)),
isTRUE(all(revision_catastro$correcto)),
abs(mean(turismo$indice_turistico)) < 1e-8,
abs(sd(turismo$indice_turistico) - 1) < 1e-8,
all(abs(comparacion_indices$media) < 1e-8) &&
all(abs(comparacion_indices$desviacion - 1) < 1e-8),
sum(comparacion$registros_auditados) == 29318,
intactos
)
)
# ===================================================
# 11. GUARDAR EVIDENCIAS
# ===================================================
guardar <- function(x, nombre) {
write.csv(
x,
file.path(carpeta, nombre),
row.names = FALSE,
fileEncoding = "UTF-8"
)
}
guardar(
comparacion,
"contraste_provincial_36b.csv"
)
guardar(
revision_catastro,
"contraste_catastro_36b.csv"
)
guardar(
ranking,
"ranking_intensidad_36b.csv"
)
guardar(
comparacion_indices,
"comparacion_indices_36b.csv"
)
guardar(
migracion,
"cobertura_migratoria_36b.csv"
)
guardar(
controles,
"controles_36b.csv"
)
write.csv(
correlacion_pearson,
file.path(carpeta, "correlacion_indices_pearson_36b.csv")
)
write.csv(
correlacion_spearman,
file.path(carpeta, "correlacion_indices_spearman_36b.csv")
)
# ===================================================
# 12. DOCUMENTAR JUSTIFICACION DEL INDICADOR
# ===================================================
if (all(controles$correcto)) {
documento <- c(
"# Justificacion del indicador turistico",
"",
paste("Fecha:", Sys.Date()),
"",
"## Definicion principal",
"",
"Intensidad provincial de la oferta turistica registrada.",
"",
"Numerador: registros turisticos ratificados distintos.",
"Denominador: poblacion provincial proyectada de 2024.",
"Escala: registros por cada 10000 habitantes.",
"",
"## Transformaciones",
"",
"IT = registros ratificados distintos / poblacion * 10000.",
"L = logaritmo natural de IT.",
"Z = (L - media provincial) / desviacion estandar provincial.",
"",
"Las 24 provincias tienen igual peso en la estandarizacion.",
"",
"## Justificacion",
"",
"La normalizacion poblacional facilita la comparacion",
"entre territorios de diferente tamano.",
"",
"El denominador de 2024 es anterior al periodo principal",
"de observacion laboral de 2025. No implica exogeneidad.",
"",
"El logaritmo reduce la influencia de valores elevados.",
"La estandarizacion facilita la interpretacion del modelo.",
"",
"## Alternativas",
"",
"- Poblacion de 2025.",
"- Identificacion mediante RUC y codigo.",
"- Inclusion de todos los estados del registro.",
"- Registros de alojamiento.",
"- Registros de alojamiento identificados de forma distinta.",
"- Oferta absoluta sin normalizacion poblacional.",
"",
"## Exclusion de la demanda migratoria",
"",
paste(
"Provincias con datos migratorios:",
migracion$provincias_con_datos,
"de 24."
),
"",
"La provincia de registro migratorio no identifica",
"necesariamente el destino turistico efectivo.",
"Los movimientos tampoco representan turistas unicos.",
"",
"No se imputan ceros a las provincias sin informacion",
"para construir el indicador principal.",
"",
"## Limitaciones",
"",
"El indicador no mide gasto, ocupacion hotelera,",
"ingresos turisticos ni empleo directo del sector.",
"",
"La fecha exacta de extraccion del catastro sigue pendiente.",
"",
"La seleccion del indicador se documento durante",
"la revision metodologica y no fue prerregistrada.",
"",
"## Validacion",
"",
"- Numeradores concordantes: 24 de 24.",
"- Poblaciones concordantes: 48 de 48.",
"- Intensidades e indices concordantes: 24 de 24.",
"- Controles computacionales: 12 de 12.",
"",
"Los resultados econometricos tienen interpretacion",
"asociativa y no causal."
)
writeLines(
enc2utf8(documento),
"documentacion/justificacion_indicador_36b.md",
useBytes = TRUE
)
}
# ===================================================
# 13. RESUMEN FINAL
# ===================================================
cat("\n===== CONTROLES DEFINITIVOS =====\n")
print(controles, row.names = FALSE)
cat("\n===== CONTROLES NO SUPERADOS =====\n")
print(
controles[!controles$correcto, ],
row.names = FALSE
)
cat("\nNumeradores concordantes:",
sum(comparacion$registros_coinciden),
"de 24\n")
cat("Poblaciones concordantes:",
sum(comparacion$poblacion_2024_coincide) +
sum(comparacion$poblacion_2025_coincide),
"de 48\n")
cat("Indices concordantes:",
sum(comparacion$indice_coincide),
"de 24\n")
cat("Controles correctos:",
sum(controles$correcto),
"de", nrow(controles), "\n")
cat("Archivos protegidos intactos:",
intactos, "\n")
cat("\n====================================\n")
if (all(controles$correcto)) {
cat("VALIDACION DEL INDICADOR 36B CORRECTA\n")
} else {
cat("VALIDACION REQUIERE REVISION\n")
}
cat("====================================\n")
cat("No se modificaron las bases.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
