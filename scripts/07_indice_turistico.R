
# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# =====================================================
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# SCRIPT 07: CONSTRUCCION DE INTENSIDAD TURISTICA
# =====================================================

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(pobecu)

# =====================================================
# 1. CONFIGURACION DEL PROYECTO
# =====================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "datos/originales/Poblacion",
  "datos/procesados",
  "resultados/auditoria",
  "resultados/tablas",
  "resultados/graficos",
  "documentacion"
)

for (carpeta in carpetas) {
  
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
}

# =====================================================
# 2. VERIFICAR BASES NECESARIAS
# =====================================================

archivos <- c(
  "datos/procesados/base_integrada_ocupados.rds",
  "datos/procesados/base_integrada_diseno.rds",
  "datos/procesados/turismo_provincial_integrado.rds"
)

print(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =====================================================
# 3. IMPORTAR BASES INTEGRADAS
# =====================================================

base_laboral <- readRDS(archivos[1])

base_diseno <- readRDS(archivos[2])

turismo <- readRDS(archivos[3])

stopifnot(
  nrow(base_laboral) == 161906,
  nrow(base_diseno) == 334786,
  nrow(turismo) == 24
)

# =====================================================
# 4. HOMOLOGAR NOMBRES PROVINCIALES
# =====================================================

limpiar_provincia <- function(x) {
  
  x <- x |>
    as.character() |>
    str_squish() |>
    str_to_lower(locale = "es") |>
    stringi::stri_trans_general("Latin-ASCII")
  
  x[x %in% c(
    "santo domingo",
    "santo domingo de los tsachilas"
  )] <- "santo domingo de los tsachilas"
  
  x
  
}

# =====================================================
# 5. RECUPERAR PROYECCIONES POBLACIONALES
# =====================================================

cat("\n===== FUENTE POBLACIONAL =====\n")

print(pobecu::pob_fuentes())

poblacion_original <- pobecu::poblacion(
  nivel = "provincia",
  anio = c(2024, 2025),
  sexo = FALSE,
  area = FALSE,
  edad = NULL
)

cat("\n===== PROYECCIONES RECUPERADAS =====\n")

print(
  as.data.frame(poblacion_original),
  row.names = FALSE
)

stopifnot(
  all(c(
    "provincia",
    "anio",
    "poblacion"
  ) %in% names(poblacion_original))
)

# Guardar extraccion del paquete.
# No corresponde al Excel original del INEC.

write.csv(
  poblacion_original,
  "datos/originales/Poblacion/proyecciones_extraidas_pobecu.csv",
  row.names = FALSE
)

# =====================================================
# 6. DOCUMENTAR FUENTE Y VERSION
# =====================================================

fuente_poblacion <- data.frame(
  
  institucion = "INEC",
  
  operacion = paste(
    "Estimaciones y proyecciones",
    "de poblacion, revision 2024"
  ),
  
  fecha_referencia =
    "30 de junio de cada anio",
  
  periodos = "2024 y 2025",
  
  intermediario = "Paquete R pobecu",
  
  version_paquete = as.character(
    packageVersion("pobecu")
  ),
  
  url_inec = paste0(
    "https://www.ecuadorencifras.gob.ec/",
    "proyecciones-poblacionales/"
  ),
  
  url_paquete =
    "https://CRAN.R-project.org/package=pobecu",
  
  fecha_extraccion = as.character(
    Sys.Date()
  )
  
)

write.csv(
  fuente_poblacion,
  "documentacion/fuente_poblacion.csv",
  row.names = FALSE
)

capture.output(
  pobecu::pob_fuentes(),
  file = "documentacion/pobecu_fuentes.txt"
)

capture.output(
  citation("pobecu"),
  file = "documentacion/cita_pobecu.txt"
)

# =====================================================
# 7. LIMPIAR Y VALIDAR POBLACION
# =====================================================

poblacion <- poblacion_original |>
  as_tibble() |>
  transmute(
    
    provincia = as.character(provincia),
    
    clave_provincia =
      limpiar_provincia(provincia),
    
    anio = as.integer(anio),
    
    poblacion = as.numeric(poblacion)
    
  )

stopifnot(
  
  nrow(poblacion) == 48,
  
  !anyNA(poblacion$clave_provincia),
  
  !anyDuplicated(
    poblacion[c("clave_provincia", "anio")]
  ),
  
  all(is.finite(poblacion$poblacion)),
  
  all(poblacion$poblacion > 0),
  
  all(poblacion$poblacion ==
        round(poblacion$poblacion)),
  
  setequal(
    poblacion$anio,
    c(2024, 2025)
  ),
  
  setequal(
    poblacion$clave_provincia,
    turismo$clave_provincia
  )
  
)

cat("\n===== COBERTURA POBLACIONAL =====\n")

print(
  poblacion |>
    count(anio)
)

# =====================================================
# 8. VALIDAR TOTALES NACIONALES
# =====================================================

totales_provinciales <- poblacion |>
  group_by(anio) |>
  summarise(
    
    total_provincias = sum(poblacion),
    
    provincias = n(),
    
    .groups = "drop"
    
  )

totales_nacionales <- pobecu::poblacion(
  
  nivel = "nacional",
  
  anio = c(2024, 2025)
  
) |>
  as_tibble() |>
  transmute(
    
    anio = as.integer(anio),
    
    total_nacional = as.numeric(poblacion)
    
  )

comparacion_poblacion <- totales_provinciales |>
  left_join(
    
    totales_nacionales,
    
    by = "anio",
    
    relationship = "one-to-one"
    
  ) |>
  mutate(
    
    diferencia =
      total_provincias - total_nacional
    
  )

cat("\n===== VALIDACION POBLACIONAL =====\n")

print(comparacion_poblacion)

stopifnot(
  all(comparacion_poblacion$provincias == 24),
  all(comparacion_poblacion$diferencia == 0)
)

write.csv(
  comparacion_poblacion,
  "resultados/auditoria/validacion_poblacion.csv",
  row.names = FALSE
)

# =====================================================
# 9. CONTRASTAR CIFRAS PUBLICADAS POR EL INEC
# =====================================================

referencia_inec <- data.frame(
  
  clave_provincia = c(
    "guayas",
    "pichincha",
    "manabi"
  ),
  
  poblacion_publicada = c(
    4739771,
    3272265,
    1699434
  )
  
)

contraste_inec <- poblacion |>
  filter(anio == 2024) |>
  inner_join(
    
    referencia_inec,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  mutate(
    
    diferencia =
      poblacion - poblacion_publicada
    
  )

cat("\n===== CONTRASTE CON PORTAL INEC =====\n")

print(contraste_inec)

write.csv(
  contraste_inec,
  "resultados/auditoria/contraste_poblacion_inec.csv",
  row.names = FALSE
)

if (
  nrow(contraste_inec) != 3 ||
  any(contraste_inec$diferencia != 0)
) {
  
  stop(
    "Revisar diferencias entre versiones poblacionales antes de continuar."
  )
  
}

# =====================================================
# 10. PREPARAR POBLACION PROVINCIAL
# =====================================================

poblacion_provincial <- poblacion |>
  select(
    clave_provincia,
    anio,
    poblacion
  ) |>
  pivot_wider(
    
    names_from = anio,
    
    values_from = poblacion,
    
    names_prefix = "poblacion_"
    
  )

stopifnot(
  
  nrow(poblacion_provincial) == 24,
  
  !anyNA(poblacion_provincial),
  
  !anyDuplicated(
    poblacion_provincial$clave_provincia
  )
  
)

print(
  poblacion_provincial,
  n = Inf
)

saveRDS(
  
  poblacion_provincial,
  
  "datos/procesados/poblacion_provincial.rds"
  
)

write.csv(
  
  poblacion_provincial,
  
  "resultados/tablas/poblacion_provincial_2024_2025.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 11. INTEGRAR POBLACION Y TURISMO
# =====================================================

turismo_indice <- turismo |>
  left_join(
    
    poblacion_provincial,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  )

stopifnot(
  
  nrow(turismo_indice) == 24,
  
  !anyNA(turismo_indice$poblacion_2024),
  
  !anyNA(turismo_indice$poblacion_2025),
  
  all(turismo_indice$poblacion_2024 > 0),
  
  all(turismo_indice$poblacion_2025 > 0)
  
)

# =====================================================
# 12. CONSTRUIR INTENSIDAD TURISTICA PRINCIPAL
# =====================================================

# Registros distintos y ratificados
# por cada 10000 habitantes.

turismo_indice <- turismo_indice |>
  mutate(
    
    intensidad_turistica =
      
      registros_id_ratificado /
      poblacion_2024 * 10000
    
  )

stopifnot(
  
  all(
    is.finite(
      turismo_indice$intensidad_turistica
    )
  ),
  
  all(
    turismo_indice$intensidad_turistica > 0
  )
  
)

# =====================================================
# 13. CONSTRUIR INDICADORES ALTERNATIVOS
# =====================================================

turismo_indice <- turismo_indice |>
  mutate(
    
    # Poblacion 2025
    
    intensidad_2025 =
      
      registros_id_ratificado /
      poblacion_2025 * 10000,
    
    # RUC combinado con codigo de establecimiento
    
    intensidad_ruc_codigo =
      
      establecimientos_id_ratificado /
      poblacion_2024 * 10000,
    
    # Incluyendo todos los estados de registro
    
    intensidad_total =
      
      registros_id_distinto /
      poblacion_2024 * 10000,
    
    # Alojamiento ratificado
    
    intensidad_alojamiento =
      
      alojamiento_ratificado /
      poblacion_2024 * 10000,
    
    # Alojamiento mediante identificador compuesto
    
    intensidad_alojamiento_id =
      
      alojamiento_id_ratificado /
      poblacion_2024 * 10000,
    
    # Numero absoluto de registros
    
    oferta_absoluta =
      registros_id_ratificado
    
  )

# =====================================================
# 14. TRANSFORMACION LOGARITMICA
# =====================================================

turismo_indice <- turismo_indice |>
  mutate(
    
    log_intensidad =
      log(intensidad_turistica),
    
    log_intensidad_2025 =
      log(intensidad_2025),
    
    log_intensidad_ruc_codigo =
      log(intensidad_ruc_codigo),
    
    log_intensidad_total =
      log(intensidad_total),
    
    log_intensidad_alojamiento =
      log(intensidad_alojamiento),
    
    log_intensidad_alojamiento_id =
      log(intensidad_alojamiento_id),
    
    log_oferta_absoluta =
      log(oferta_absoluta)
    
  )

variables_log <- c(
  
  "log_intensidad",
  
  "log_intensidad_2025",
  
  "log_intensidad_ruc_codigo",
  
  "log_intensidad_total",
  
  "log_intensidad_alojamiento",
  
  "log_intensidad_alojamiento_id",
  
  "log_oferta_absoluta"
  
)

stopifnot(
  all(vapply(
    
    turismo_indice[variables_log],
    
    function(x) all(is.finite(x)),
    
    logical(1)
    
  ))
)

# =====================================================
# 15. ESTANDARIZAR A NIVEL PROVINCIAL
# =====================================================

# Cada provincia participa una sola vez.
# No se estandariza sobre los microdatos.

estandarizar <- function(x) {
  
  stopifnot(
    all(is.finite(x)),
    sd(x) > 0
  )
  
  as.numeric(scale(x))
  
}

turismo_indice <- turismo_indice |>
  mutate(
    
    indice_turistico =
      estandarizar(log_intensidad),
    
    indice_2025 =
      estandarizar(log_intensidad_2025),
    
    indice_ruc_codigo =
      estandarizar(log_intensidad_ruc_codigo),
    
    indice_total =
      estandarizar(log_intensidad_total),
    
    indice_alojamiento =
      estandarizar(log_intensidad_alojamiento),
    
    indice_alojamiento_id =
      estandarizar(log_intensidad_alojamiento_id),
    
    indice_oferta_absoluta =
      estandarizar(log_oferta_absoluta)
    
  )

stopifnot(
  
  abs(mean(turismo_indice$indice_turistico)) <
    0.000001,
  
  abs(sd(turismo_indice$indice_turistico) - 1) <
    0.000001
  
)

# =====================================================
# 16. CLASIFICACION DESCRIPTIVA EN TERCILES
# =====================================================

# Los terciles se utilizaran en graficos.
# El modelo principal utilizara el indice continuo.

turismo_indice <- turismo_indice |>
  
  arrange(
    intensidad_turistica,
    clave_provincia
  ) |>
  
  mutate(
    
    tercil_turistico =
      ntile(intensidad_turistica, 3),
    
    nivel_turistico = factor(
      
      tercil_turistico,
      
      levels = 1:3,
      
      labels = c(
        "Bajo",
        "Medio",
        "Alto"
      )
      
    )
    
  )

cat("\n===== TERCILES TURISTICOS =====\n")

print(
  table(turismo_indice$nivel_turistico)
)

# =====================================================
# 17. CLASIFICACION PROVINCIAL
# =====================================================

ranking <- turismo_indice |>
  
  arrange(
    desc(intensidad_turistica)
  ) |>
  
  mutate(
    
    posicion = min_rank(
      desc(intensidad_turistica)
    )
    
  ) |>
  
  select(
    
    posicion,
    
    provincia,
    
    poblacion_2024,
    
    poblacion_2025,
    
    registros_id_ratificado,
    
    intensidad_turistica,
    
    indice_turistico,
    
    nivel_turistico
    
  )

cat("\n===== INTENSIDAD TURISTICA PROVINCIAL =====\n")

print(
  ranking,
  n = Inf,
  width = Inf
)

write.csv(
  
  ranking,
  
  "resultados/tablas/ranking_intensidad_turistica.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 18. CORRELACION ENTRE INDICADORES
# =====================================================

variables_indices <- c(
  
  "indice_turistico",
  
  "indice_2025",
  
  "indice_ruc_codigo",
  
  "indice_total",
  
  "indice_alojamiento",
  
  "indice_alojamiento_id",
  
  "indice_oferta_absoluta"
  
)

correlaciones <- cor(
  
  turismo_indice[variables_indices],
  
  method = "pearson"
  
)

cat("\n===== MATRIZ DE CORRELACIONES =====\n")

print(
  round(correlaciones, 4)
)

write.csv(
  
  correlaciones,
  
  "resultados/tablas/correlaciones_indices_turisticos.csv"
  
)

# =====================================================
# 19. ESTADISTICAS DESCRIPTIVAS
# =====================================================

descriptivos <- data.frame(
  
  variable = variables_indices,
  
  media = sapply(
    
    turismo_indice[variables_indices],
    
    mean
    
  ),
  
  desviacion = sapply(
    
    turismo_indice[variables_indices],
    
    sd
    
  ),
  
  minimo = sapply(
    
    turismo_indice[variables_indices],
    
    min
    
  ),
  
  maximo = sapply(
    
    turismo_indice[variables_indices],
    
    max
    
  )
  
)

print(descriptivos, row.names = FALSE)

write.csv(
  
  descriptivos,
  
  "resultados/tablas/descriptivos_indice_turistico.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 20. GRAFICO DE INTENSIDAD TURISTICA
# =====================================================

grafico_intensidad <- ggplot(
  
  turismo_indice,
  
  aes(
    
    x = reorder(
      provincia,
      intensidad_turistica
    ),
    
    y = intensidad_turistica,
    
    fill = nivel_turistico
    
  )
  
) +
  
  geom_col(width = 0.72) +
  
  coord_flip() +
  
  scale_fill_manual(
    
    values = c(
      
      "Bajo" = "#A6CEE3",
      
      "Medio" = "#3690C0",
      
      "Alto" = "#034E7B"
      
    )
    
  ) +
  
  labs(
    
    title = "Intensidad turistica provincial",
    
    subtitle = paste(
      "Registros ratificados distintos",
      "por cada 10.000 habitantes"
    ),
    
    x = NULL,
    
    y = "Registros por 10.000 habitantes",
    
    fill = "Tercil",
    
    caption = paste(
      "Fuente: Catastro Turistico Nacional",
      "e INEC, proyecciones 2024."
    )
    
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    legend.position = "bottom",
    
    plot.title = element_text(
      face = "bold"
    ),
    
    panel.grid.major.y = element_blank()
    
  )

print(grafico_intensidad)

ggsave(
  
  filename =
    "resultados/graficos/intensidad_turistica_provincial.png",
  
  plot = grafico_intensidad,
  
  width = 10,
  
  height = 8,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 21. INCORPORAR INDICADORES A BASE LABORAL
# =====================================================

# Incorporar solo las nuevas variables.
# Evitar duplicar columnas existentes.

variables_nuevas <- setdiff(
  
  names(turismo_indice),
  
  names(base_laboral)
  
)

turismo_union <- turismo_indice |>
  select(
    
    clave_provincia,
    
    all_of(variables_nuevas)
    
  )

stopifnot(
  
  !anyDuplicated(
    turismo_union$clave_provincia
  )
  
)

base_modelos <- base_laboral |>
  left_join(
    
    turismo_union,
    
    by = "clave_provincia",
    
    relationship = "many-to-one"
    
  )

stopifnot(
  
  nrow(base_modelos) == 161906,
  
  !anyNA(base_modelos$indice_turistico),
  
  !anyDuplicated(
    base_modelos$id_persona
  )
  
)

# =====================================================
# 22. INCORPORAR INDICADORES A BASE MUESTRAL
# =====================================================

base_modelos_diseno <- base_diseno |>
  left_join(
    
    turismo_union,
    
    by = "clave_provincia",
    
    relationship = "many-to-one"
    
  )

stopifnot(
  
  nrow(base_modelos_diseno) == 334786,
  
  !anyDuplicated(
    base_modelos_diseno$id_persona
  ),
  
  sum(
    base_modelos_diseno$dominio_ocupados
  ) == 161906,
  
  !anyNA(
    
    base_modelos_diseno$indice_turistico[
      base_modelos_diseno$dominio_ocupados
    ]
    
  )
  
)

# =====================================================
# 23. VALIDAR RESULTADOS LABORALES
# =====================================================

porcentaje <- weighted.mean(
  
  base_modelos$calidad_empleo,
  
  base_modelos$fexp
  
) * 100

stopifnot(
  
  sum(
    base_modelos$calidad_empleo == 1
  ) == 70722,
  
  abs(porcentaje - 38.50451) <
    0.00001,
  
  n_distinct(
    base_modelos$clave_provincia
  ) == 24,
  
  n_distinct(
    base_modelos_diseno$estrato
  ) == 150,
  
  n_distinct(
    base_modelos_diseno$upm
  ) == 7780
  
)

# =====================================================
# 24. RESUMEN LABORAL SEGUN INTENSIDAD
# =====================================================

resumen_niveles <- base_modelos |>
  
  group_by(nivel_turistico) |>
  
  summarise(
    
    provincias = n_distinct(
      clave_provincia
    ),
    
    observaciones = n(),
    
    empleo_adecuado =
      sum(calidad_empleo == 1),
    
    porcentaje_ponderado =
      weighted.mean(
        calidad_empleo,
        fexp
      ) * 100,
    
    .groups = "drop"
    
  )

cat("\n===== EMPLEO SEGUN INTENSIDAD TURISTICA =====\n")

print(
  
  resumen_niveles,
  
  n = Inf,
  
  width = Inf
  
)

write.csv(
  
  resumen_niveles,
  
  "resultados/tablas/empleo_nivel_turistico.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 25. GRAFICO DESCRIPTIVO DE EMPLEO
# =====================================================

grafico_empleo <- ggplot(
  
  resumen_niveles,
  
  aes(
    
    x = nivel_turistico,
    
    y = porcentaje_ponderado,
    
    fill = nivel_turistico
    
  )
  
) +
  
  geom_col(width = 0.55) +
  
  geom_text(
    
    aes(
      
      label = sprintf(
        "%.2f%%",
        porcentaje_ponderado
      )
      
    ),
    
    vjust = -0.5
    
  ) +
  
  scale_fill_manual(
    
    values = c(
      
      "Bajo" = "#A6CEE3",
      
      "Medio" = "#3690C0",
      
      "Alto" = "#034E7B"
      
    )
    
  ) +
  
  scale_y_continuous(
    
    labels = function(x) {
      paste0(x, "%")
    },
    
    limits = c(0, 105),
    
    breaks = seq(0, 100, 20)
    
  ) +
  
  labs(
    
    title = "Empleo adecuado e intensidad turistica",
    
    subtitle =
      "Porcentaje ponderado entre personas ocupadas",
    
    x = "Nivel de intensidad turistica",
    
    y = "Empleo adecuado",
    
    caption = paste(
      "Fuente: ENEMDU anual 2025,",
      "Catastro Turistico e INEC.",
      "Comparacion descriptiva."
    )
    
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    legend.position = "none",
    
    plot.title = element_text(
      face = "bold"
    )
    
  )

print(grafico_empleo)

ggsave(
  
  filename =
    "resultados/graficos/empleo_intensidad_turistica.png",
  
  plot = grafico_empleo,
  
  width = 8,
  
  height = 6,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 26. GUARDAR BASES PARA MODELOS
# =====================================================

saveRDS(
  
  turismo_indice,
  
  "datos/procesados/turismo_indice_provincial.rds"
  
)

saveRDS(
  
  base_modelos,
  
  "datos/procesados/base_modelos_ocupados.rds"
  
)

saveRDS(
  
  base_modelos_diseno,
  
  "datos/procesados/base_modelos_diseno.rds"
  
)

write.csv(
  
  turismo_indice,
  
  "resultados/tablas/turismo_indice_provincial.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 27. DOCUMENTACION METODOLOGICA
# =====================================================

notas <- c(
  
  "# Construccion del indicador turistico",
  
  "",
  
  "## Indicador principal",
  
  "",
  
  paste(
    "Registros turisticos distintos y ratificados",
    "por cada 10000 habitantes."
  ),
  
  paste(
    "El numerador no representa necesariamente",
    "establecimientos fisicos unicos u operativos."
  ),
  
  paste(
    "La poblacion corresponde a la proyeccion INEC",
    "revision 2024, extraida mediante pobecu."
  ),
  
  "Se utiliza la poblacion de 2024 como denominador principal.",
  
  "",
  
  "## Transformacion",
  
  "",
  
  "Se aplica logaritmo natural a la intensidad positiva.",
  
  paste(
    "El logaritmo se estandariza utilizando",
    "las 24 provincias con igual peso."
  ),
  
  paste(
    "Una unidad del indice representa una desviacion",
    "estandar de la intensidad logaritmica provincial."
  ),
  
  "",
  
  "## Indicadores alternativos",
  
  "",
  
  "- Poblacion de 2025.",
  
  "- RUC combinado con codigo de establecimiento.",
  
  "- Registros distintos incluyendo todos los estados.",
  
  "- Registros de alojamiento ratificados.",
  
  "- Alojamiento identificado mediante RUC y codigo.",
  
  "- Numero absoluto de registros ratificados distintos.",
  
  "",
  
  "## Limitaciones",
  
  "",
  
  "El indicador mide intensidad de oferta registrada.",
  
  "No mide crecimiento turistico a traves del tiempo.",
  
  "No mide directamente visitantes o gasto turistico.",
  
  "Las entradas migratorias se conservan como dato complementario.",
  
  "Los terciles se utilizan para comparaciones descriptivas.",
  
  "Los modelos principales emplearan el indicador continuo.",
  
  paste(
    "La variacion del indicador proviene de",
    "24 unidades territoriales."
  ),
  
  "Los resultados no se interpretan causalmente.",
  
  paste(
    "La extraccion poblacional debe contrastarse",
    "con los tabulados originales del INEC."
  )
  
)

writeLines(
  
  notas,
  
  "documentacion/metodologia_indice_turistico.md"
  
)

# =====================================================
# 28. VERIFICAR ARCHIVOS GENERADOS
# =====================================================

salidas <- c(
  
  "datos/procesados/turismo_indice_provincial.rds",
  
  "datos/procesados/base_modelos_ocupados.rds",
  
  "datos/procesados/base_modelos_diseno.rds",
  
  "resultados/tablas/ranking_intensidad_turistica.csv",
  
  "resultados/tablas/poblacion_provincial_2024_2025.csv",
  
  "resultados/tablas/correlaciones_indices_turisticos.csv",
  
  "resultados/tablas/empleo_nivel_turistico.csv",
  
  "resultados/graficos/intensidad_turistica_provincial.png",
  
  "resultados/graficos/empleo_intensidad_turistica.png",
  
  "documentacion/metodologia_indice_turistico.md"
  
)

print(data.frame(
  
  archivo = salidas,
  
  existe = file.exists(salidas)
  
))

stopifnot(
  all(file.exists(salidas))
)

# =====================================================
# 29. REGISTRO DE SOFTWARE
# =====================================================

capture.output(
  
  sessionInfo(),
  
  file = "resultados/auditoria/sessionInfo_07.txt"
  
)

# =====================================================
# 30. RESUMEN FINAL
# =====================================================

cat("\n========================================\n")

cat("SCRIPT 07 COMPLETADO CORRECTAMENTE\n")

cat("========================================\n")

cat(
  
  "Provincias:",
  
  nrow(turismo_indice),
  
  "\n"
  
)

cat(
  
  "Registros ratificados distintos:",
  
  sum(
    turismo_indice$registros_id_ratificado
  ),
  
  "\n"
  
)

cat(
  
  "Poblacion total 2024:",
  
  sum(
    turismo_indice$poblacion_2024
  ),
  
  "\n"
  
)

cat(
  
  "Poblacion total 2025:",
  
  sum(
    turismo_indice$poblacion_2025
  ),
  
  "\n"
  
)

cat(
  
  "Media del indice turistico:",
  
  mean(
    turismo_indice$indice_turistico
  ),
  
  "\n"
  
)

cat(
  
  "Desviacion del indice:",
  
  sd(
    turismo_indice$indice_turistico
  ),
  
  "\n"
  
)

cat(
  
  "Registros laborales:",
  
  nrow(base_modelos),
  
  "\n"
  
)

cat(
  
  "Registros para diseno:",
  
  nrow(base_modelos_diseno),
  
  "\n"
  
)

cat(
  
  "Porcentaje ponderado:",
  
  porcentaje,
  
  "\n"
  
)

cat("POBLACION PROVINCIAL INCORPORADA\n")
cat("INDICADOR TURISTICO CONSTRUIDO\n")
cat("INDICADORES ALTERNATIVOS GUARDADOS\n")
cat("TABLAS Y GRAFICOS GENERADOS\n")
cat("BASES PREPARADAS PARA MODELOS\n")
cat("========================================\n")
