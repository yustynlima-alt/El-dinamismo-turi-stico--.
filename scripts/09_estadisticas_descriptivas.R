# IMPRESION COMPATIBLE 99E
imprimir_99e <- function(x, ...) {
  argumentos <- list(...)
  if (is.data.frame(x)) {
    argumentos$n <- NULL
    argumentos$width <- NULL
  }
  do.call(base::print, c(list(x), argumentos))
}


# =====================================================
# UNIVERSIDAD NACIONAL DE LOJA
# CARRERA DE ECONOMIA
# =====================================================
# TURISMO Y CALIDAD DEL EMPLEO EN ECUADOR
# SCRIPT 09: ESTADISTICAS DESCRIPTIVAS
# =====================================================

library(dplyr)
library(survey)
library(ggplot2)
library(ggrepel)
library(stringr)

# =====================================================
# 1. CONFIGURACION
# =====================================================

stopifnot(file.exists("_quarto.yml"))

carpetas <- c(
  "resultados/tablas",
  "resultados/graficos",
  "resultados/auditoria",
  "documentacion"
)

for (carpeta in carpetas) {
  dir.create(
    carpeta,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

options(survey.lonely.psu = "fail")

# =====================================================
# 2. VERIFICAR ARCHIVOS
# =====================================================

archivos <- c(
  "datos/procesados/diseno_enemdu_ocupados.rds",
  "datos/procesados/turismo_indice_provincial.rds",
  "resultados/tablas/empleo_provincial_diseno.csv",
  "resultados/tablas/empleo_intensidad_diseno.csv"
)

imprimir_99e(data.frame(
  archivo = archivos,
  existe = file.exists(archivos)
))

stopifnot(all(file.exists(archivos)))

# =====================================================
# 3. IMPORTAR BASES
# =====================================================

diseno <- readRDS(archivos[1])

turismo <- readRDS(archivos[2])

empleo_provincial <- read.csv(
  archivos[3],
  stringsAsFactors = FALSE
)

empleo_intensidad <- read.csv(
  archivos[4],
  stringsAsFactors = FALSE
)

base <- diseno$variables

stopifnot(
  nrow(base) == 161906,
  nrow(turismo) == 24,
  nrow(empleo_provincial) == 24,
  n_distinct(base$clave_provincia) == 24
)

cat("\n===== BASE DESCRIPTIVA =====\n")

cat("Observaciones:", nrow(base), "\n")
cat("Variables:", ncol(base), "\n")

# =====================================================
# 4. VALIDAR VARIABLES PRINCIPALES
# =====================================================

variables <- c(
  "calidad_empleo",
  "indice_turistico",
  "intensidad_turistica",
  "edad",
  "mujer",
  "urbano",
  "educacion_factor",
  "fexp"
)

stopifnot(
  all(variables %in% names(base)),
  !anyNA(base[variables]),
  all(base$fexp > 0),
  all(is.finite(base$fexp))
)

# =====================================================
# 5. DICCIONARIO DE VARIABLES DEL MODELO
# =====================================================

diccionario <- data.frame(
  
  variable = c(
    "calidad_empleo",
    "indice_turistico",
    "intensidad_turistica",
    "edad",
    "edad_cuadrado",
    "mujer",
    "urbano",
    "educacion_factor",
    "fexp"
  ),
  
  descripcion = c(
    "Empleo adecuado/pleno",
    "Indice de intensidad turistica estandarizado",
    "Registros ratificados por 10000 habitantes",
    "Edad en anios",
    "Edad elevada al cuadrado",
    "Sexo femenino",
    "Residencia urbana",
    "Nivel educativo",
    "Factor de expansion"
  ),
  
  tipo = c(
    "Binaria",
    "Continua",
    "Continua",
    "Continua discreta",
    "Continua discreta",
    "Binaria",
    "Binaria",
    "Categorica",
    "Continua"
  ),
  
  funcion_modelo = c(
    "Dependiente",
    "Explicativa principal",
    "Indicador original",
    "Control",
    "Control",
    "Control",
    "Control",
    "Control",
    "Ponderacion"
  ),
  
  nivel_medicion = c(
    "Individual",
    "Provincial",
    "Provincial",
    "Individual",
    "Individual",
    "Individual",
    "Individual",
    "Individual",
    "Individual"
  )
  
)

imprimir_99e(diccionario, row.names = FALSE)

write.csv(
  diccionario,
  "resultados/tablas/diccionario_modelo.csv",
  row.names = FALSE
)

# =====================================================
# 6. ESTADISTICAS DESCRIPTIVAS NUMERICAS
# =====================================================

variables_numericas <- c(
  "calidad_empleo",
  "indice_turistico",
  "intensidad_turistica",
  "edad",
  "mujer",
  "urbano"
)

describir <- function(variable) {
  
  x <- base[[variable]]
  
  w <- base$fexp
  
  media_ponderada <- weighted.mean(x, w)
  
  desviacion_ponderada <- sqrt(
    weighted.mean(
      (x - media_ponderada)^2,
      w
    )
  )
  
  estimacion <- survey::svymean(
    reformulate(variable),
    design = diseno
  )
  
  data.frame(
    
    variable = variable,
    
    observaciones = length(x),
    
    media_simple = mean(x),
    
    media_ponderada = media_ponderada,
    
    desviacion_simple = sd(x),
    
    desviacion_ponderada =
      desviacion_ponderada,
    
    error_estandar =
      as.numeric(survey::SE(estimacion)),
    
    minimo = min(x),
    
    maximo = max(x)
    
  )
  
}

descriptivos <- bind_rows(
  lapply(
    variables_numericas,
    describir
  )
)

cat("\n===== ESTADISTICAS DESCRIPTIVAS =====\n")

imprimir_99e(
  descriptivos,
  row.names = FALSE
)

write.csv(
  descriptivos,
  "resultados/tablas/descriptivos_variables.csv",
  row.names = FALSE
)

# =====================================================
# 7. CARACTERISTICAS INDIVIDUALES
# =====================================================

diseno <- update(
  
  diseno,
  
  sexo = factor(
    mujer,
    levels = c(0, 1),
    labels = c("Hombre", "Mujer")
  ),
  
  area_residencia = factor(
    urbano,
    levels = c(0, 1),
    labels = c("Rural", "Urbana")
  ),
  
  grupo_edad = cut(
    edad,
    breaks = c(15, 25, 35, 45, 55, 65, Inf),
    right = FALSE,
    labels = c(
      "15-24",
      "25-34",
      "35-44",
      "45-54",
      "55-64",
      "65 y mas"
    )
  )
  
)

base <- diseno$variables

# =====================================================
# 8. EMPLEO ADECUADO POR CARACTERISTICAS
# =====================================================

resumir_grupo <- function(variable) {
  
  estimacion <- survey::svyby(
    
    ~calidad_empleo,
    
    reformulate(variable),
    
    design = diseno,
    
    FUN = survey::svymean,
    
    na.rm = TRUE,
    
    vartype = c("se", "ci"),
    
    level = 0.95,
    
    keep.names = FALSE
    
  )
  
  estimacion <- as.data.frame(
    estimacion
  )
  
  resultados <- data.frame(
    
    categoria = as.character(
      estimacion[[variable]]
    ),
    
    porcentaje_empleo_adecuado =
      estimacion$calidad_empleo * 100,
    
    error_estandar_pp =
      estimacion$se * 100,
    
    limite_inferior =
      estimacion$ci_l * 100,
    
    limite_superior =
      estimacion$ci_u * 100
    
  )
  
  frecuencias <- base |>
    group_by(
      categoria = as.character(
        .data[[variable]]
      )
    ) |>
    summarise(
      
      observaciones = n(),
      
      total_ponderado = sum(fexp),
      
      .groups = "drop"
      
    ) |>
    mutate(
      
      porcentaje_poblacion =
        total_ponderado /
        sum(total_ponderado) * 100
      
    )
  
  resultados |>
    left_join(
      frecuencias,
      by = "categoria",
      relationship = "one-to-one"
    ) |>
    mutate(
      variable = variable,
      .before = 1
    )
  
}

caracteristicas <- c(
  "sexo",
  "area_residencia",
  "educacion_factor",
  "grupo_edad",
  "nivel_turistico"
)

tabla_caracteristicas <- bind_rows(
  
  lapply(
    caracteristicas,
    resumir_grupo
  )
  
)

cat("\n===== CARACTERISTICAS INDIVIDUALES =====\n")

imprimir_99e(
  as.data.frame(tabla_caracteristicas),
  row.names = FALSE
)

write.csv(
  tabla_caracteristicas,
  "resultados/tablas/empleo_caracteristicas.csv",
  row.names = FALSE
)

# =====================================================
# 9. DISTRIBUCION EDUCATIVA
# =====================================================

tabla_educacion <- tabla_caracteristicas |>
  filter(
    variable == "educacion_factor"
  )

cat("\n===== DISTRIBUCION EDUCATIVA =====\n")

imprimir_99e(
  tabla_educacion,
  width = Inf
)

write.csv(
  tabla_educacion,
  "resultados/tablas/descriptivos_educacion.csv",
  row.names = FALSE
)

# =====================================================
# 10. ESTADISTICAS SEGUN CALIDAD DEL EMPLEO
# =====================================================

comparacion_empleo <- base |>
  group_by(calidad_empleo) |>
  summarise(
    
    observaciones = n(),
    
    total_ponderado = sum(fexp),
    
    edad_promedio =
      weighted.mean(edad, fexp),
    
    porcentaje_mujeres =
      weighted.mean(mujer, fexp) * 100,
    
    porcentaje_urbano =
      weighted.mean(urbano, fexp) * 100,
    
    porcentaje_superior =
      weighted.mean(
        educacion == 5,
        fexp
      ) * 100,
    
    intensidad_promedio =
      weighted.mean(
        intensidad_turistica,
        fexp
      ),
    
    indice_promedio =
      weighted.mean(
        indice_turistico,
        fexp
      ),
    
    .groups = "drop"
    
  ) |>
  mutate(
    
    condicion_laboral = if_else(
      
      calidad_empleo == 1,
      
      "Empleo adecuado",
      
      "Otros empleos"
      
    ),
    
    .before = 1
    
  )

cat("\n===== COMPARACION POR CALIDAD LABORAL =====\n")

imprimir_99e(
  comparacion_empleo,
  width = Inf
)

write.csv(
  comparacion_empleo,
  "resultados/tablas/comparacion_calidad_empleo.csv",
  row.names = FALSE
)

# =====================================================
# 11. HOMOLOGAR NOMBRES PROVINCIALES
# =====================================================

limpiar_provincia <- function(x) {
  
  x <- x |>
    as.character() |>
    str_squish() |>
    str_to_lower(locale = "es") |>
    stringi::stri_trans_general(
      "Latin-ASCII"
    )
  
  x[x %in% c(
    "santo domingo",
    "santo domingo de los tsachilas"
  )] <- "santo domingo de los tsachilas"
  
  x
  
}

empleo_provincial <- empleo_provincial |>
  mutate(
    clave_provincia =
      limpiar_provincia(provincia)
  )

stopifnot(
  !anyDuplicated(
    empleo_provincial$clave_provincia
  ),
  
  setequal(
    empleo_provincial$clave_provincia,
    turismo$clave_provincia
  )
)

# =====================================================
# 12. RESUMEN MUESTRAL POR PROVINCIA
# =====================================================

muestra_provincial <- base |>
  group_by(clave_provincia) |>
  summarise(
    
    observaciones = n(),
    
    ocupados_ponderados = sum(fexp),
    
    .groups = "drop"
    
  )

# =====================================================
# 13. INTEGRAR RESULTADOS PROVINCIALES
# =====================================================

tabla_provincial <- turismo |>
  
  select(
    provincia,
    clave_provincia,
    poblacion_2024,
    registros_id_ratificado,
    intensidad_turistica,
    indice_turistico,
    nivel_turistico
  ) |>
  
  left_join(
    
    empleo_provincial |>
      select(-provincia),
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  
  left_join(
    
    muestra_provincial,
    
    by = "clave_provincia",
    
    relationship = "one-to-one"
    
  ) |>
  
  arrange(
    desc(intensidad_turistica)
  )

stopifnot(
  
  nrow(tabla_provincial) == 24,
  
  !anyNA(tabla_provincial),
  
  sum(tabla_provincial$observaciones) ==
    161906
  
)

cat("\n===== RESULTADOS PROVINCIALES =====\n")

imprimir_99e(
  tabla_provincial,
  n = Inf,
  width = Inf
)

write.csv(
  tabla_provincial,
  "resultados/tablas/descriptivos_provinciales.csv",
  row.names = FALSE
)

# =====================================================
# 14. CORRELACION DESCRIPTIVA PROVINCIAL
# =====================================================

# Cada provincia tiene igual peso.
# No se calculan las correlaciones repitiendo
# el indicador en las 161906 observaciones.

pearson <- cor(
  
  tabla_provincial$indice_turistico,
  
  tabla_provincial$porcentaje,
  
  method = "pearson"
  
)

spearman <- cor(
  
  tabla_provincial$indice_turistico,
  
  tabla_provincial$porcentaje,
  
  method = "spearman"
  
)

sin_galapagos <- tabla_provincial |>
  filter(
    clave_provincia != "galapagos"
  )

pearson_sin_galapagos <- cor(
  
  sin_galapagos$indice_turistico,
  
  sin_galapagos$porcentaje,
  
  method = "pearson"
  
)

spearman_sin_galapagos <- cor(
  
  sin_galapagos$indice_turistico,
  
  sin_galapagos$porcentaje,
  
  method = "spearman"
  
)

tabla_correlaciones <- data.frame(
  
  metodo = c(
    "Pearson",
    "Spearman",
    "Pearson sin Galapagos",
    "Spearman sin Galapagos"
  ),
  
  provincias = c(
    24, 24, 23, 23
  ),
  
  correlacion = c(
    pearson,
    spearman,
    pearson_sin_galapagos,
    spearman_sin_galapagos
  )
  
)

cat("\n===== CORRELACIONES PROVINCIALES =====\n")

imprimir_99e(tabla_correlaciones)

write.csv(
  tabla_correlaciones,
  "resultados/tablas/correlacion_turismo_empleo.csv",
  row.names = FALSE
)

# =====================================================
# 15. DESCRIPTIVOS DEL INDICE PROVINCIAL
# =====================================================

descriptivos_provinciales <- data.frame(
  
  variable = c(
    "Intensidad turistica",
    "Indice estandarizado",
    "Empleo adecuado (%)"
  ),
  
  media = c(
    
    mean(
      tabla_provincial$intensidad_turistica
    ),
    
    mean(
      tabla_provincial$indice_turistico
    ),
    
    mean(
      tabla_provincial$porcentaje
    )
    
  ),
  
  desviacion = c(
    
    sd(
      tabla_provincial$intensidad_turistica
    ),
    
    sd(
      tabla_provincial$indice_turistico
    ),
    
    sd(
      tabla_provincial$porcentaje
    )
    
  ),
  
  minimo = c(
    
    min(
      tabla_provincial$intensidad_turistica
    ),
    
    min(
      tabla_provincial$indice_turistico
    ),
    
    min(
      tabla_provincial$porcentaje
    )
    
  ),
  
  maximo = c(
    
    max(
      tabla_provincial$intensidad_turistica
    ),
    
    max(
      tabla_provincial$indice_turistico
    ),
    
    max(
      tabla_provincial$porcentaje
    )
    
  )
  
)

imprimir_99e(descriptivos_provinciales)

write.csv(
  descriptivos_provinciales,
  "resultados/tablas/descriptivos_nivel_provincial.csv",
  row.names = FALSE
)

# =====================================================
# 16. TEMA GENERAL DE GRAFICOS
# =====================================================

tema_investigacion <- theme_minimal(
  base_size = 12
) +
  
  theme(
    
    plot.title = element_text(
      face = "bold"
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0
    ),
    
    legend.position = "bottom",
    
    panel.grid.minor = element_blank()
    
  )

colores <- c(
  "Bajo" = "#A6CEE3",
  "Medio" = "#3690C0",
  "Alto" = "#034E7B"
)

# =====================================================
# 17. GRAFICO DE EMPLEO PROVINCIAL
# =====================================================

grafico_provincial <- ggplot(
  
  tabla_provincial,
  
  aes(
    
    x = porcentaje,
    
    y = reorder(
      provincia,
      porcentaje
    )
    
  )
  
) +
  
  geom_segment(
    
    aes(
      x = limite_inferior,
      xend = limite_superior,
      yend = provincia
    ),
    
    linewidth = 0.7,
    
    color = "#52758A"
    
  ) +
  
  geom_point(
    
    color = "#034E7B",
    
    size = 2.8
    
  ) +
  
  geom_vline(
    
    xintercept = 38.50451,
    
    linetype = "dashed",
    
    color = "#D97706"
    
  ) +
  
  scale_x_continuous(
    
    labels = function(x) {
      paste0(x, "%")
    }
    
  ) +
  
  labs(
    
    title =
      "Empleo adecuado por provincia",
    
    subtitle =
      "Estimaciones ponderadas e intervalos de confianza al 95%",
    
    x = "Porcentaje entre ocupados",
    
    y = NULL,
    
    caption =
      "Fuente: ENEMDU anual 2025. Linea discontinua: estimacion nacional."
    
  ) +
  
  tema_investigacion

imprimir_99e(grafico_provincial)

ggsave(
  
  "resultados/graficos/empleo_provincial_ic95.png",
  
  plot = grafico_provincial,
  
  width = 10,
  
  height = 9,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 18. GRAFICO DE TURISMO Y EMPLEO
# =====================================================

grafico_asociacion <- ggplot(
  
  tabla_provincial,
  
  aes(
    
    x = indice_turistico,
    
    y = porcentaje
    
  )
  
) +
  
  geom_point(
    
    aes(color = nivel_turistico),
    
    size = 3
    
  ) +
  
  ggrepel::geom_text_repel(
    
    aes(label = provincia),
    
    size = 3,
    
    seed = 123,
    
    max.overlaps = Inf
    
  ) +
  
  scale_color_manual(
    values = colores
  ) +
  
  labs(
    
    title =
      "Intensidad turistica y empleo adecuado",
    
    subtitle =
      "Comparacion descriptiva de las 24 provincias",
    
    x =
      "Indice turistico estandarizado",
    
    y =
      "Empleo adecuado (%)",
    
    color =
      "Intensidad",
    
    caption =
      "Fuente: ENEMDU 2025, Catastro Turistico e INEC."
    
  ) +
  
  tema_investigacion

imprimir_99e(grafico_asociacion)

ggsave(
  
  "resultados/graficos/asociacion_turismo_empleo.png",
  
  plot = grafico_asociacion,
  
  width = 12,
  
  height = 8,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 19. GRAFICO DE INTENSIDAD CON IC
# =====================================================

empleo_intensidad$nivel_turistico <- factor(
  
  empleo_intensidad$nivel_turistico,
  
  levels = c(
    "Bajo",
    "Medio",
    "Alto"
  )
  
)

grafico_niveles <- ggplot(
  
  empleo_intensidad,
  
  aes(
    
    x = nivel_turistico,
    
    y = porcentaje,
    
    fill = nivel_turistico
    
  )
  
) +
  
  geom_col(
    width = 0.55
  ) +
  
  geom_errorbar(
    
    aes(
      
      ymin = limite_inferior,
      
      ymax = limite_superior
      
    ),
    
    width = 0.12,
    
    linewidth = 0.8
    
  ) +
  
  geom_text(
    
    aes(
      
      y = limite_superior + 2,
      
      label = sprintf(
        "%.2f%%",
        porcentaje
      )
      
    ),
    
    size = 4
    
  ) +
  
  scale_fill_manual(
    values = colores
  ) +
  
  scale_y_continuous(
    
    limits = c(0, 60),
    
    labels = function(x) {
      paste0(x, "%")
    }
    
  ) +
  
  labs(
    
    title =
      "Empleo adecuado segun intensidad turistica",
    
    subtitle =
      "Intervalos de confianza al 95% del diseno muestral",
    
    x =
      "Nivel de intensidad turistica",
    
    y =
      "Empleo adecuado",
    
    caption =
      "Fuente: ENEMDU 2025. Comparacion descriptiva, no causal."
    
  ) +
  
  tema_investigacion +
  
  theme(
    legend.position = "none"
  )

imprimir_99e(grafico_niveles)

ggsave(
  
  "resultados/graficos/empleo_intensidad_ic95.png",
  
  plot = grafico_niveles,
  
  width = 9,
  
  height = 6,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 20. GRAFICO POR NIVEL EDUCATIVO
# =====================================================

grafico_educacion <- ggplot(
  
  tabla_educacion,
  
  aes(
    
    x = porcentaje_empleo_adecuado,
    
    y = reorder(
      categoria,
      porcentaje_empleo_adecuado
    )
    
  )
  
) +
  
  geom_segment(
    
    aes(
      x = limite_inferior,
      xend = limite_superior,
      yend = categoria
    ),
    
    linewidth = 0.8,
    
    color = "#52758A"
    
  ) +
  
  geom_point(
    
    size = 3,
    
    color = "#034E7B"
    
  ) +
  
  scale_x_continuous(
    
    labels = function(x) {
      paste0(x, "%")
    }
    
  ) +
  
  labs(
    
    title =
      "Empleo adecuado segun nivel educativo",
    
    subtitle =
      "Estimaciones ponderadas e intervalos al 95%",
    
    x =
      "Porcentaje de empleo adecuado",
    
    y = NULL,
    
    caption =
      "Fuente: ENEMDU anual 2025."
    
  ) +
  
  tema_investigacion

imprimir_99e(grafico_educacion)

ggsave(
  
  "resultados/graficos/empleo_educacion.png",
  
  plot = grafico_educacion,
  
  width = 10,
  
  height = 6,
  
  dpi = 300,
  
  bg = "white"
  
)

# =====================================================
# 21. DOCUMENTACION METODOLOGICA
# =====================================================

notas <- c(
  
  "# Estadisticas descriptivas",
  
  "",
  
  "El analisis comprende 161906 registros de ocupados.",
  
  "Se utilizan los factores de expansion de la ENEMDU 2025.",
  
  "Los errores estandar se calculan con el diseno muestral.",
  
  "La calidad del empleo se aproxima mediante empleo adecuado.",
  
  "El indicador turistico se construye a escala provincial.",
  
  "Las medias individuales y provinciales tienen distintos denominadores.",
  
  "La estandarizacion del indice utiliza las 24 provincias con igual peso.",
  
  "La correlacion territorial utiliza una observacion por provincia.",
  
  "Se incluye una comparacion descriptiva sin Galapagos.",
  
  "Las correlaciones no identifican relaciones causales.",
  
  "Los intervalos de confianza descriptivos no sustituyen la inferencia agrupada por provincia en los modelos."
  
)

writeLines(
  
  notas,
  
  "documentacion/estadisticas_descriptivas.md"
  
)

# =====================================================
# 22. VALIDAR RESULTADOS GENERADOS
# =====================================================

salidas <- c(
  
  "resultados/tablas/diccionario_modelo.csv",
  
  "resultados/tablas/descriptivos_variables.csv",
  
  "resultados/tablas/empleo_caracteristicas.csv",
  
  "resultados/tablas/descriptivos_educacion.csv",
  
  "resultados/tablas/comparacion_calidad_empleo.csv",
  
  "resultados/tablas/descriptivos_provinciales.csv",
  
  "resultados/tablas/correlacion_turismo_empleo.csv",
  
  "resultados/tablas/descriptivos_nivel_provincial.csv",
  
  "resultados/graficos/empleo_provincial_ic95.png",
  
  "resultados/graficos/asociacion_turismo_empleo.png",
  
  "resultados/graficos/empleo_intensidad_ic95.png",
  
  "resultados/graficos/empleo_educacion.png",
  
  "documentacion/estadisticas_descriptivas.md"
  
)

inventario <- data.frame(
  
  archivo = salidas,
  
  existe = file.exists(salidas)
  
)

imprimir_99e(inventario)

stopifnot(all(inventario$existe))

write.csv(
  
  inventario,
  
  "resultados/auditoria/salidas_script_09.csv",
  
  row.names = FALSE
  
)

# =====================================================
# 23. REGISTRAR VERSIONES
# =====================================================

capture.output(
  
  sessionInfo(),
  
  file = "resultados/auditoria/sessionInfo_09.txt"
  
)

# =====================================================
# 24. RESUMEN FINAL
# =====================================================

cat("\n========================================\n")
cat("SCRIPT 09 COMPLETADO CORRECTAMENTE\n")
cat("========================================\n")

cat(
  
  "Observaciones:",
  
  nrow(base),
  
  "\n"
  
)

cat(
  
  "Provincias:",
  
  nrow(tabla_provincial),
  
  "\n"
  
)

cat(
  
  "Empleo adecuado ponderado:",
  
  weighted.mean(
    base$calidad_empleo,
    base$fexp
  ) * 100,
  
  "\n"
  
)

cat(
  
  "Correlacion Pearson:",
  
  pearson,
  
  "\n"
  
)

cat(
  
  "Correlacion Spearman:",
  
  spearman,
  
  "\n"
  
)

cat(
  
  "Correlacion Pearson sin Galapagos:",
  
  pearson_sin_galapagos,
  
  "\n"
  
)

cat(
  
  "Correlacion Spearman sin Galapagos:",
  
  spearman_sin_galapagos,
  
  "\n"
  
)

cat("8 TABLAS DESCRIPTIVAS GENERADAS\n")
cat("4 GRAFICOS GENERADOS\n")
cat("DOCUMENTACION METODOLOGICA GUARDADA\n")
cat("BASES ORIGINALES SIN MODIFICACIONES\n")
cat("========================================\n")
