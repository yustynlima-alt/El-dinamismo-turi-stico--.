# ============================================================
# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# Turismo y calidad del empleo en Ecuador
# SCRIPT 10: MODELOS ECONOMETRICOS LOGIT, PROBIT Y LINEAL
# Ejecutar desde la raiz del proyecto; no instalar paquetes aqui.
# ============================================================

library(survey)
library(dplyr)
library(sandwich)

stopifnot(file.exists("_quarto.yml"))
for (carpeta in c("resultados/tablas", "resultados/auditoria",
                  "resultados/graficos", "documentacion", "datos/procesados")) {
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
}
options(survey.lonely.psu = "fail")

# 1. Cargar diseno del dominio de ocupados y limitar columnas en memoria.
ruta <- "datos/procesados/diseno_enemdu_ocupados.rds"
stopifnot(file.exists(ruta))
diseno <- readRDS(ruta)
variables <- c("calidad_empleo", "indice_turistico", "edad", "edad_cuadrado",
               "mujer", "urbano", "educacion_factor", "fexp", "clave_provincia")
stopifnot(inherits(diseno, "survey.design"),
          all(variables %in% names(diseno$variables)),
          nrow(diseno$variables) == 161906,
          !anyNA(diseno$variables[variables]))
# Se mantienen los componentes de conglomerados, estratos y probabilidades
# del objeto survey, sin volver a declarar el diseno desde el dominio.
diseno$variables <- as.data.frame(diseno$variables[variables])
diseno <- update(diseno, educacion_factor = relevel(factor(educacion_factor),
                                                   ref = "Educacion basica"))
base <- diseno$variables
base$peso_modelo <- as.numeric(weights(diseno))
stopifnot(all(is.finite(base$peso_modelo)), all(base$peso_modelo > 0),
          isTRUE(all.equal(base$peso_modelo, as.numeric(base$fexp), tolerance = 1e-8)),
          all(base$calidad_empleo %in% 0:1), all(base$mujer %in% 0:1),
          all(base$urbano %in% 0:1), all(is.finite(base$indice_turistico)),
          all(base$edad_cuadrado == base$edad^2),
          abs(weighted.mean(base$calidad_empleo, base$peso_modelo)*100 - 38.50451) < 1e-5)
base$peso_modelo <- base$peso_modelo / mean(base$peso_modelo)
G <- length(unique(base$clave_provincia))
stopifnot(G == 24)
revision <- base |> group_by(clave_provincia) |>
  summarise(n = n(), valores_indice = n_distinct(indice_turistico),
            .groups = "drop")
stopifnot(all(revision$valores_indice == 1))
write.csv(revision, "resultados/auditoria/variacion_provincial_10.csv", row.names = FALSE)
cat("Muestra:", nrow(base), " | Provincias:", G, "\n")
cat("Grados de libertad del diseno:", survey::degf(diseno), "\n")

# 2. Especificaciones fijadas antes de estimar.
f1 <- calidad_empleo ~ indice_turistico
f2 <- calidad_empleo ~ indice_turistico + edad + edad_cuadrado +
  mujer + urbano + educacion_factor
# Sin efectos fijos provinciales: absorberian el indice provincial.
# Referencias: hombre, rural, educacion basica.

# 3. Modelos de encuesta y su equivalente ponderado para agrupacion territorial.
# Los coeficientes de ambos deben coincidir numericamente; las varianzas no.
# Se usan pesos normalizados en glm/lm solo por estabilidad numerica.
# Se usa quasibinomial para evitar advertencias por pesos no enteros.
cat("\nEstimando M1: Logit sin controles...\n")
m1 <- survey::svyglm(f1, design = diseno, family = quasibinomial("logit"),
                     na.action = na.fail, control = glm.control(maxit = 50))
g1 <- glm(f1, data = base, weights = peso_modelo,
          family = quasibinomial("logit"), na.action = na.fail,
          control = glm.control(maxit = 50))
cat("Estimando M2: Logit ajustado...\n")
m2 <- survey::svyglm(f2, design = diseno, family = quasibinomial("logit"),
                     na.action = na.fail, control = glm.control(maxit = 50))
g2 <- glm(f2, data = base, weights = peso_modelo,
          family = quasibinomial("logit"), na.action = na.fail,
          control = glm.control(maxit = 50))
cat("Estimando M3: Probit ajustado...\n")
m3 <- survey::svyglm(f2, design = diseno, family = quasibinomial("probit"),
                     na.action = na.fail, control = glm.control(maxit = 50))
g3 <- glm(f2, data = base, weights = peso_modelo,
          family = quasibinomial("probit"), na.action = na.fail,
          control = glm.control(maxit = 50))
cat("Estimando M4: modelo de probabilidad lineal ajustado...\n")
m4 <- survey::svyglm(f2, design = diseno, family = gaussian(), na.action = na.fail)
g4 <- lm(f2, data = base, weights = peso_modelo, na.action = na.fail)

modelos <- list(M1 = m1, M2 = m2, M3 = m3, M4 = m4)
modelos_pond <- list(M1 = g1, M2 = g2, M3 = g3, M4 = g4)
etiquetas <- c(M1 = "Logit sin controles", M2 = "Logit ajustado",
               M3 = "Probit ajustado", M4 = "Probabilidad lineal ajustada")

# 4. Validar convergencia, muestra y equivalencia de coeficientes.
diagnosticos <- bind_rows(lapply(names(modelos), function(id) {
  m <- modelos[[id]]; g <- modelos_pond[[id]]
  stopifnot(nobs(m) == nrow(base), nobs(g) == nrow(base),
            identical(names(coef(m)), names(coef(g))),
            all(is.finite(coef(m))), all(is.finite(coef(g))),
            isTRUE(m$converged),
            if (inherits(g, "glm")) isTRUE(g$converged) else TRUE)
  dif <- max(abs(coef(m) - coef(g)))
  stopifnot(dif < 1e-5)
  pr <- as.numeric(fitted(g))
  data.frame(modelo = id, especificacion = etiquetas[[id]], n = nobs(g),
             provincias = G, gl_diseno = m$df.residual,
             diferencia_max_coef = dif, prediccion_min = min(pr),
             prediccion_max = max(pr),
             predicciones_fuera_01 = sum(pr < 0 | pr > 1),
             brier_ponderado = weighted.mean((base$calidad_empleo - pr)^2,
                                             base$peso_modelo))
}))
print(as.data.frame(diagnosticos), row.names = FALSE)
write.csv(diagnosticos, "resultados/auditoria/diagnosticos_modelos_10.csv", row.names = FALSE)

# 5. Dos matrices de varianza por modelo.
# Taylor: estratos y UPM de ENEMDU, aproximacion del script 08.
# HC1 provincial: permite correlacion dentro de provincia, t con G-1 gl.
# Son dos aproximaciones distintas, no un ajuste simultaneo del diseno.
# Con 24 clusters, la inferencia provincial debe tratarse con cautela.
var_taylor <- lapply(modelos, vcov)
var_prov <- lapply(modelos_pond, function(m) {
  sandwich::vcovCL(m, cluster = base$clave_provincia,
                   type = "HC1", cadjust = TRUE)
})

# 6. Tabla de coeficientes, errores, IC y valores p.
resumir_coef <- function(id, V, metodo, gl) {
  b <- coef(modelos[[id]])
  V <- V[names(b), names(b), drop = FALSE]
  ee <- sqrt(diag(V))
  stopifnot(all(is.finite(ee)), all(ee > 0), gl > 0)
  crit <- qt(0.975, df = gl)
  lo <- b - crit * ee; hi <- b + crit * ee
  logit <- id %in% c("M1", "M2")
  data.frame(modelo = id, especificacion = etiquetas[[id]], inferencia = metodo,
             termino = names(b), coeficiente = unname(b), error_estandar = unname(ee),
             gl = gl, estadistico_t = unname(b/ee),
             p_valor = unname(2*pt(abs(b/ee), df = gl, lower.tail = FALSE)),
             limite_inferior = unname(lo), limite_superior = unname(hi),
             odds_ratio = if (logit) unname(exp(b)) else NA_real_,
             or_inferior = if (logit) unname(exp(lo)) else NA_real_,
             or_superior = if (logit) unname(exp(hi)) else NA_real_,
             observaciones = nrow(base), provincias = G, row.names = NULL)
}
coeficientes <- bind_rows(lapply(names(modelos), function(id) {
  bind_rows(resumir_coef(id, var_taylor[[id]], "Taylor_ENEMDU", modelos[[id]]$df.residual),
            resumir_coef(id, var_prov[[id]], "HC1_provincia", G-1))
}))
write.csv(coeficientes, "resultados/tablas/coeficientes_modelos_10.csv", row.names = FALSE)
resultado_turismo <- coeficientes |> filter(termino == "indice_turistico")
write.csv(resultado_turismo, "resultados/tablas/resultados_turismo_10.csv", row.names = FALSE)
cat("\n===== COEFICIENTE DEL INDICE TURISTICO =====\n")
print(as.data.frame(resultado_turismo |> select(modelo, inferencia, coeficiente,
  error_estandar, gl, p_valor, limite_inferior, limite_superior, odds_ratio)), row.names = FALSE)

# 7. Efecto marginal promedio ponderado del indice (derivada local).
# Logit: beta * p*(1-p); Probit: beta * dnorm(eta); lineal: beta.
# IC delta condicionados a las covariables observadas y sus pesos.
# No incluyen incertidumbre adicional de la distribucion de covariables.
# El efecto se expresa en puntos porcentuales por unidad del indice.
ame <- function(id, V, metodo, gl) {
  m <- modelos_pond[[id]]
  b <- coef(m)
  X <- model.matrix(m)[, names(b), drop = FALSE]
  j <- match("indice_turistico", names(b))
  w <- base$peso_modelo / sum(base$peso_modelo)
  eta <- as.numeric(X %*% b)
  if (id %in% c("M1", "M2")) {
    p <- plogis(eta); derivada <- p*(1-p); segunda <- derivada*(1-2*p)
  } else if (id == "M3") {
    derivada <- dnorm(eta); segunda <- -eta*derivada
  } else {
    derivada <- rep(1, nrow(X)); segunda <- rep(0, nrow(X))
  }
  promedio <- b[j]*sum(w*derivada)
  grad <- b[j]*as.numeric(crossprod(X, w*segunda))
  grad[j] <- grad[j] + sum(w*derivada)
  V <- V[names(b), names(b), drop = FALSE]
  var_ame <- as.numeric(crossprod(grad, V %*% grad))
  stopifnot(is.finite(var_ame), var_ame > 0)
  ee <- sqrt(var_ame); crit <- qt(.975, gl)
  data.frame(modelo = id, especificacion = etiquetas[[id]], inferencia = metodo,
             efecto_marginal_pp = unname(promedio)*100,
             error_estandar_pp = ee*100,
             limite_inferior_pp = unname(promedio-crit*ee)*100,
             limite_superior_pp = unname(promedio+crit*ee)*100,
             gl = gl, p_valor = unname(2*pt(abs(promedio/ee), gl, lower.tail = FALSE)),
             observaciones = nrow(base), provincias = G)
}
efectos <- bind_rows(lapply(names(modelos), function(id) {
  bind_rows(ame(id, var_taylor[[id]], "Taylor_ENEMDU", modelos[[id]]$df.residual),
            ame(id, var_prov[[id]], "HC1_provincia", G-1))
}))
write.csv(efectos, "resultados/tablas/efectos_marginales_10.csv", row.names = FALSE)
cat("\n===== EFECTOS MARGINALES DEL INDICE (pp) =====\n")
print(as.data.frame(efectos), row.names = FALSE)

# 8. Grafico comparable: efectos marginales, no coeficientes de distintas escalas.
if (requireNamespace("ggplot2", quietly = TRUE)) {
  library(ggplot2)
  g <- ggplot(efectos, aes(x = modelo, y = efecto_marginal_pp, color = inferencia)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_errorbar(aes(ymin = limite_inferior_pp, ymax = limite_superior_pp),
                  width = .12, position = position_dodge(width = .45)) +
    geom_point(size = 2.5, position = position_dodge(width = .45)) +
    labs(title = "Intensidad turistica y empleo adecuado",
         subtitle = "Efectos marginales promedio ponderados e IC 95% condicionales",
         x = "Modelo", y = "Puntos porcentuales por unidad del indice", color = "Inferencia",
         caption = "ENEMDU 2025. HC1 provincial con 23 gl. Asociaciones, no efectos causales.") +
    theme_minimal(base_size = 12) + theme(legend.position = "bottom")
  ggsave("resultados/graficos/efectos_marginales_10.png", g,
         width = 10, height = 6, dpi = 300, bg = "white")
}

# 9. Guardar objetos privados para uso posterior. Contienen microdatos.
saveRDS(list(modelos_diseno = modelos, modelos_ponderados = modelos_pond,
             vcov_taylor = var_taylor, vcov_provincia = var_prov,
             formulas = list(simple = f1, ajustada = f2),
             provincias = G), "datos/procesados/modelos_econometricos_10.rds")

# 10. Documentar decisiones y limitaciones.
writeLines(c(
  "# Modelos econometricos", "",
  "M1: Logit sin controles. M2: Logit ajustado (principal).",
  "M3: Probit ajustado. M4: modelo de probabilidad lineal ajustado.",
  "Controles: edad, edad al cuadrado, sexo, residencia urbana y educacion categorica.",
  "Referencias: hombre, rural y educacion basica.",
  "Se conserva el dominio de 161906 ocupados de las 24 provincias.",
  "El indice mide intensidad de oferta registrada, no crecimiento ni visitas.",
  "Una unidad equivale a una desviacion estandar del logaritmo de intensidad entre provincias.",
  "Se presentan varianzas Taylor del diseno ENEMDU y HC1 agrupadas por provincia por separado.",
  "La segunda usa t con 23 grados de libertad; no integra simultaneamente la estratificacion.",
  "Con solo 24 grupos y posible influencia de Galapagos, la inferencia territorial es aproximada.",
  "Los efectos marginales son derivadas promedio ponderadas con IC delta condicionales.",
  "Los odds ratios son razones de momios, no cambios porcentuales de probabilidad.",
  "No se incluyen efectos fijos provinciales porque absorberian el indicador provincial.",
  "Se omiten entradas migratorias del modelo principal por cobertura y validez territorial.",
  "El modelo lineal es una comprobacion; puede predecir fuera del intervalo 0-1.",
  "No se interpretan los coeficientes como efectos causales.",
  "Las pruebas de robustez del script 11 evaluaran influencia provincial y mediciones alternativas."
), "documentacion/modelos_econometricos.md")
capture.output(sessionInfo(), file = "resultados/auditoria/sessionInfo_10.txt")
salidas <- c("resultados/tablas/coeficientes_modelos_10.csv",
             "resultados/tablas/resultados_turismo_10.csv",
             "resultados/tablas/efectos_marginales_10.csv",
             "resultados/auditoria/diagnosticos_modelos_10.csv",
             "datos/procesados/modelos_econometricos_10.rds",
             "documentacion/modelos_econometricos.md")
stopifnot(all(file.exists(salidas)), all(file.info(salidas)$size > 0))
cat("\n========================================\n")
cat("SCRIPT 10 COMPLETADO CORRECTAMENTE\n")
cat("Observaciones:", nrow(base), "\n")
cat("Provincias:", G, "\n")
cat("Modelos estimados:", length(modelos), "\n")
cat("Inferencia: Taylor ENEMDU y HC1 provincial (separadas)\n")
cat("TABLAS Y OBJETOS GUARDADOS\n")
cat("========================================\n")
