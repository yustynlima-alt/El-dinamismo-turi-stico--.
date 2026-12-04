# =====================================================
# ISSUE #1
# 32. VALIDACION DE FUENTES Y METODOLOGIA
# =====================================================
(function() {
stopifnot(file.exists("_quarto.yml"))
dir.create(
"resultados/auditoria",
recursive = TRUE,
showWarnings = FALSE
)
cat("\n====================================\n")
cat("ISSUE #1 - VALIDACION METODOLOGICA\n")
cat("====================================\n")
# ===================================================
# 1. INVENTARIO DE FUENTES ORIGINALES
# ===================================================
fuentes <- data.frame(
fuente = c(
"ENEMDU",
"Catastro turistico",
"ESI",
"Proyecciones poblacionales",
"Base analitica original"
),
archivo = c(
"datos/originales/ENEMDU/BDDenemdu_personas_2025_anual.sav",
"datos/originales/MINTUR/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx",
"datos/originales/ESI/ESI2025.csv",
"datos/originales/Poblacion/proyecciones_extraidas_pobecu.csv",
"datos/BASE DE DATOS.xlsx"
),
institucion = c(
"INEC",
"MINTUR",
"INEC",
"INEC mediante pobecu",
"Elaboracion propia"
),
periodo = c(
"Enero-diciembre 2025",
"Archivo febrero 2025; corte pendiente",
"2025",
"2024 y 2025",
"2025"
),
unidad = c(
"Registro individual",
"Registro turistico",
"Movimiento migratorio",
"Provincia-anio",
"Registro individual ocupado"
),
url = c(
"https://www.ecuadorencifras.gob.ec/enemdu-anual/",
"https://www.datosabiertos.gob.ec/dataset/catastro-turistico-total/resource/d50f12b0-ee90-4539-a256-f30ab59ea88e",
"https://www.ecuadorencifras.gob.ec/entradas-y-salidas-internacionales/",
"https://www.ecuadorencifras.gob.ec/proyecciones-poblacionales/",
NA_character_
),
stringsAsFactors = FALSE
)
fuentes$existe <- file.exists(fuentes$archivo)
fuentes$MB <- round(
file.info(fuentes$archivo)$size / 1024^2,
2
)
fuentes$md5 <- unname(
tools::md5sum(fuentes$archivo)
)
cat("\n===== INVENTARIO DE FUENTES =====\n")
print(
fuentes[, c(
"fuente", "periodo", "existe", "MB"
)],
row.names = FALSE
)
write.csv(
fuentes,
"resultados/auditoria/fuentes_issue1_32.csv",
row.names = FALSE
)
stopifnot(all(fuentes$existe))
# ===================================================
# 2. CARGAR VARIABLES LABORALES
# ===================================================
cat("\n===== MICRODATOS ENEMDU =====\n")
# Leer solo las variables necesarias
enemdu <- haven::read_sav(
fuentes$archivo[1],
col_select = c(condact, p03, fexp)
)
enemdu$condact <- as.numeric(
haven::zap_labels(enemdu$condact)
)
enemdu$p03 <- as.numeric(
haven::zap_labels(enemdu$p03)
)
enemdu$fexp <- as.numeric(
haven::zap_labels(enemdu$fexp)
)
cat("Registros totales:", nrow(enemdu), "\n")
cat("\nCondicion de actividad:\n")
print(table(
enemdu$condact,
useNA = "ifany"
))
# ===================================================
# 3. DEFINIR UNIVERSOS LABORALES
# ===================================================
edad_valida <- (
!is.na(enemdu$p03) &
enemdu$p03 >= 15
)
adecuado <- (
edad_valida &
enemdu$condact %in% 1
)
ocupados <- (
edad_valida &
enemdu$condact %in% 1:6
)
desocupados <- (
edad_valida &
enemdu$condact %in% 7:8
)
pea <- ocupados | desocupados
stopifnot(
all(is.finite(enemdu$fexp[pea])),
all(enemdu$fexp[pea] > 0)
)
universos <- data.frame(
categoria = c(
"Empleo adecuado",
"Ocupados",
"Desocupados",
"PEA"
),
registros = c(
sum(adecuado),
sum(ocupados),
sum(desocupados),
sum(pea)
),
estimacion_ponderada = c(
sum(enemdu$fexp[adecuado]),
sum(enemdu$fexp[ocupados]),
sum(enemdu$fexp[desocupados]),
sum(enemdu$fexp[pea])
)
)
cat("\n===== UNIVERSOS LABORALES =====\n")
print(universos, row.names = FALSE)
# ===================================================
# 4. VALIDAR INDICADORES
# ===================================================
tasa_adecuado_pea <- (
sum(enemdu$fexp[adecuado]) /
sum(enemdu$fexp[pea])
) * 100
tasa_adecuado_ocupados <- (
sum(enemdu$fexp[adecuado]) /
sum(enemdu$fexp[ocupados])
) * 100
tasa_desempleo <- (
sum(enemdu$fexp[desocupados]) /
sum(enemdu$fexp[pea])
) * 100
validacion <- data.frame(
indicador = c(
"Empleo adecuado sobre PEA",
"Empleo adecuado sobre ocupados",
"Desempleo sobre PEA"
),
calculado = c(
tasa_adecuado_pea,
tasa_adecuado_ocupados,
tasa_desempleo
),
referencia = c(
37.1,
38.50,
3.6
),
fuente_referencia = c(
"INEC anual 2025",
"Investigacion propia",
"INEC anual 2025"
),
decimales = c(1, 2, 1)
)
validacion$diferencia_pp <- (
validacion$calculado -
validacion$referencia
)
validacion$coincide <- mapply(
function(a, b, d) {
abs(round(a, d) - b) < 1e-8
},
validacion$calculado,
validacion$referencia,
validacion$decimales
)
cat("\n===== VALIDACION DE INDICADORES =====\n")
print(validacion, row.names = FALSE)
write.csv(
universos,
"resultados/auditoria/universos_laborales_32.csv",
row.names = FALSE
)
write.csv(
validacion,
"resultados/auditoria/validacion_inec_32.csv",
row.names = FALSE
)
# ===================================================
# 5. REVISAR POBLACION UTILIZADA
# ===================================================
cat("\n===== PROYECCIONES POBLACIONALES =====\n")
poblacion <- read.csv(
fuentes$archivo[4],
stringsAsFactors = FALSE
)
cat("Registros:", nrow(poblacion), "\n")
cat("\nVariables disponibles:\n")
print(names(poblacion))
cat("\nPrimeros registros:\n")
print(head(poblacion, 6))
# ===================================================
# 6. REVISAR CATASTRO TURISTICO
# ===================================================
cat("\n===== CATASTRO TURISTICO =====\n")
hojas <- readxl::excel_sheets(
fuentes$archivo[2]
)
cat("Hojas del archivo original:\n")
print(hojas)
# ===================================================
# 7. RESUMEN
# ===================================================
cat("\n===== RESUMEN FINAL =====\n")
cat("Fuentes disponibles:",
sum(fuentes$existe),
"de", nrow(fuentes), "\n")
cat("Registros ocupados:",
sum(ocupados), "\n")
cat("Registros con empleo adecuado:",
sum(adecuado), "\n")
cat("Indicadores concordantes:",
sum(validacion$coincide),
"de", nrow(validacion), "\n")
cat("\n====================================\n")
cat("VALIDACION INICIAL ISSUE #1 TERMINADA\n")
cat("====================================\n")
cat("No se modificaron las bases originales.\n")
cat("No se ejecutaron modelos econometricos.\n")
})()
