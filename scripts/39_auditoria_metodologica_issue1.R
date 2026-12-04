auditar_39 <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    cat("\n====================================\n")
    cat("39. AUDITORIA METODOLOGICA DEFINITIVA\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. PROTEGER ARCHIVOS
    # ===================================================
    
    protegidos <- c(
        "renv.lock",
        "references.bib",
        "index.qmd",
        "_quarto.yml",
        "scripts/14_integracion_quarto.R",
        "datos/procesados/base_modelos_ocupados.rds",
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/turismo_indice_provincial.rds",
        "datos/procesados/modelos_econometricos_10.rds",
        list.files(
            "capitulos",
            pattern = "\\.qmd$",
            full.names = TRUE
        ),
        list.files(
            "resultados/tablas/finales",
            pattern = "\\.csv$",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    # ===================================================
    # 2. FUNCIONES AUXILIARES
    # ===================================================
    
    leer <- function(nombre) {
        
        archivo <- file.path(carpeta, nombre)
        
        if (!file.exists(archivo)) {
            stop("Falta evidencia: ", archivo)
        }
        
        read.csv(
            archivo,
            stringsAsFactors = FALSE,
            check.names = FALSE
        )
        
    }
    
    guardar <- function(x, nombre) {
        
        write.csv(
            x,
            file.path(carpeta, nombre),
            row.names = FALSE,
            fileEncoding = "UTF-8"
        )
        
    }
    
    controles <- data.frame(
        etapa = character(),
        evidencia = character(),
        correctos = integer(),
        evaluados = integer(),
        correcto = logical()
    )
    
    verificar <- function(
        etapa,
        archivo,
        columna,
        esperado
    ) {
        
        tabla <- leer(archivo)
        
        stopifnot(columna %in% names(tabla))
        
        valores <- as.logical(tabla[[columna]])
        
        correctos <- sum(valores %in% TRUE)
        
        controles <<- rbind(
            controles,
            data.frame(
                etapa = etapa,
                evidencia = archivo,
                correctos = correctos,
                evaluados = nrow(tabla),
                correcto = (
                    nrow(tabla) == esperado &&
                        correctos == esperado &&
                        !anyNA(valores)
                )
            )
        )
        
    }
    
    # ===================================================
    # 3. VALIDAR EVIDENCIAS DE LOS PASOS 32 A 38
    # ===================================================
    
    verificar(
        "32 - Fuentes originales",
        "fuentes_issue1_32.csv",
        "existe", 5
    )
    
    verificar(
        "32 - Indicadores laborales",
        "validacion_inec_32.csv",
        "coincide", 3
    )
    
    catastro <- leer("validacion_catastro_33b.csv")
    
    evaluables <- !is.na(catastro$esperado)
    
    controles <- rbind(
        controles,
        data.frame(
            etapa = "33 - Catastro turistico",
            evidencia = "validacion_catastro_33b.csv",
            correctos = sum(
                catastro$coincide[evaluables] %in% TRUE
            ),
            evaluados = sum(evaluables),
            correcto = (
                sum(evaluables) == 8 &&
                    isTRUE(all(catastro$coincide[evaluables]))
            )
        )
    )
    
    verificar(
        "34A - Estructura poblacional",
        "controles_poblacion_34a.csv",
        "correcto", 8
    )
    
    verificar(
        "34B - Contraste poblacional oficial",
        "controles_poblacion_34b.csv",
        "correcto", 7
    )
    
    verificar(
        "34B - Cifras provinciales oficiales",
        "contraste_completo_inec_34b.csv",
        "coincide", 48
    )
    
    verificar(
        "35B - Bases econometricas",
        "controles_35b.csv",
        "correcto", 50
    )
    
    verificar(
        "36 - Indicador turistico consolidado",
        "controles_consolidados_36.csv",
        "correcto", 12
    )
    
    verificar(
        "36C - Identificadores de alojamiento",
        "controles_36c.csv",
        "correcto", 8
    )
    
    verificar(
        "37 - Diseno muestral consolidado",
        "controles_consolidados_37.csv",
        "correcto", 18
    )
    
    verificar(
        "37C - Intervalos de confianza",
        "controles_37c.csv",
        "correcto", 7
    )
    
    verificar(
        "38B - Validacion matricial CR2",
        "prueba_numerica_cr2_38b.csv",
        "coincide", 2
    )
    
    verificar(
        "38B-2 - Validacion externa CR2",
        "controles_externos_cr2_38b2.csv",
        "correcto", 5
    )
    
    verificar(
        "38B-2 - Calculo CR2",
        "controles_38b.csv",
        "correcto", 10
    )
    
    verificar(
        "38C - Consolidacion econometrica",
        "controles_38c.csv",
        "correcto", 15
    )
    
    cat("\n===== AUDITORIA CONSOLIDADA =====\n")
    
    print(controles, row.names = FALSE)
    
    guardar(controles, "controles_integrales_39.csv")
    
    stopifnot(all(controles$correcto))
    
    # ===================================================
    # 4. VERIFICAR RESULTADOS PRINCIPALES
    # ===================================================
    
    bases <- leer("bases_econometricas_35b.csv")
    
    diseno <- leer("resumen_diseno_37b.csv")
    
    territorio <- leer("contraste_provincial_36b.csv")
    
    variacion <- leer("variacion_territorial_37b.csv")
    
    cr2 <- leer("resultado_cr2_38b.csv")
    
    robustez <- read.csv(
        "resultados/tablas/finales/T08_robustez.csv"
    )
    
    stopifnot(
        nrow(bases) == 2,
        all(bases$ocupados == 161906),
        all(bases$adecuado == 70722),
        all(bases$otras_ocupaciones == 91184),
        all(bases$errores_codificacion == 0),
        
        nrow(diseno) == 1,
        diseno$estratos == 150,
        diseno$upm_anidadas == 7780,
        diseno$gl_diseno == 7630,
        
        nrow(territorio) == 24,
        all(territorio$registros_coinciden),
        all(territorio$poblacion_2024_coincide),
        all(territorio$poblacion_2025_coincide),
        all(territorio$indice_coincide),
        
        sum(territorio$registros_auditados) == 29318,
        sum(territorio$poblacion_oficial_2024) == 17966573,
        
        nrow(variacion) == 24,
        all(variacion$valores_distintos_indice == 1),
        
        nrow(cr2) == 1,
        cr2$observaciones == 161906,
        cr2$provincias == 24,
        cr2$parametros == 10
    )
    
    cat("\nResultados principales concordantes: TRUE\n")
    
    # ===================================================
    # 5. CONSTRUIR TABLA DEFINITIVA DE INFERENCIA
    # ===================================================
    
    historico <- read.csv(
        paste0(
            "resultados/tablas/finales/",
            "T10_inferencia_modelo_principal.csv"
        ),
        stringsAsFactors = FALSE
    )
    
    columnas <- c(
        "inferencia",
        "coeficiente",
        "error_estandar",
        "gl",
        "p_valor",
        "limite_inferior",
        "limite_superior"
    )
    
    stopifnot(
        all(columnas %in% names(historico)),
        nrow(historico) == 3
    )
    
    inferencia <- rbind(
        historico[, columnas],
        
        data.frame(
            inferencia = "CR2 linealizado - Satterthwaite",
            coeficiente = cr2$coeficiente,
            error_estandar = cr2$error_estandar,
            gl = cr2$grados_libertad,
            p_valor = cr2$p_valor,
            limite_inferior = cr2$ic95_inferior,
            limite_superior = cr2$ic95_superior
        )
    )
    
    inferencia$significativo_5pct <- (
        inferencia$p_valor < 0.05
    )
    
    inferencia$significativo_10pct <- (
        inferencia$p_valor < 0.10
    )
    
    inferencia$odds_ratio <- exp(
        inferencia$coeficiente
    )
    
    inferencia$or_inferior <- exp(
        inferencia$limite_inferior
    )
    
    inferencia$or_superior <- exp(
        inferencia$limite_superior
    )
    
    stopifnot(
        nrow(inferencia) == 4,
        all(abs(
            inferencia$coeficiente -
                cr2$coeficiente
        ) < 1e-6),
        
        all(abs(
            inferencia$p_valor -
                2 * pt(
                    -abs(
                        inferencia$coeficiente /
                            inferencia$error_estandar
                    ),
                    df = inferencia$gl
                )
        ) < 1e-7)
    )
    
    cat("\n===== TABLA DEFINITIVA DE INFERENCIA =====\n")
    
    print(inferencia, row.names = FALSE)
    
    guardar(
        inferencia,
        "inferencia_definitiva_39.csv"
    )
    
    # ===================================================
    # 6. IDENTIFICAR RESULTADOS DE ROBUSTEZ
    # ===================================================
    
    principal <- robustez[
        grepl("^Principal", robustez$escenario),
    ]
    
    sin_pichincha <- robustez[
        grepl(
            "^Sin pichincha",
            robustez$escenario,
            ignore.case = TRUE
        ),
    ]
    
    alojamiento <- robustez[
        robustez$indicador == "indice_alojamiento",
    ]
    
    stopifnot(
        nrow(principal) == 1,
        nrow(sin_pichincha) == 1,
        nrow(alojamiento) == 1
    )
    
    sensibilidad <- rbind(
        principal,
        sin_pichincha,
        alojamiento
    )
    
    sensibilidad$reduccion_marginal_pct <- (
        1 -
            sensibilidad$efecto_marginal_pp /
            principal$efecto_marginal_pp
    ) * 100
    
    cat("\n===== SENSIBILIDAD ECONOMETRICA =====\n")
    
    print(
        sensibilidad[, c(
            "escenario",
            "coeficiente",
            "p_valor",
            "efecto_marginal_pp",
            "p_marginal",
            "reduccion_marginal_pct"
        )],
        row.names = FALSE
    )
    
    guardar(
        sensibilidad,
        "sensibilidad_principal_39.csv"
    )
    
    # ===================================================
    # 7. MATRIZ DE LAS NUEVE ACTIVIDADES DEL ISSUE #1
    # ===================================================
    
    actividades <- data.frame(
        
        numero = 1:9,
        
        actividad = c(
            "Identificar fuentes oficiales, periodos y unidades",
            "Documentar reconstruccion de la base analitica",
            "Definir y justificar el indicador turistico",
            "Verificar cobertura y comparabilidad provincial",
            "Validar la variable calidad del empleo",
            "Evaluar el diseno muestral y las ponderaciones",
            "Diferenciar variacion individual y provincial",
            "Definir la especificacion econometrica principal",
            "Mantener interpretaciones asociativas"
        ),
        
        estado = c(
            "Avanzada con limitacion",
            "Validada computacionalmente",
            "Validada computacionalmente",
            "Validada computacionalmente",
            "Validada computacionalmente",
            "Validada computacionalmente",
            "Validada computacionalmente",
            "Consolidada retrospectivamente",
            "Documentada; integrar al manuscrito"
        ),
        
        evidencia = c(
            "Pasos 32, 33 y 34",
            "35A y 35B: 50 controles",
            "36B y 36C: indicador principal y alternativas",
            "24 provincias y 48 cifras poblacionales",
            "161906 ocupados; cero errores de codificacion",
            "37B y 37C: 18 controles consolidados",
            "Un valor turistico dentro de cada provincia",
            "38B-2 y 38C: inferencia CR2 linealizada",
            "Estrategia econometrica 38C"
        ),
        
        observacion = c(
            "Fecha efectiva del catastro pendiente",
            "Base provisional sin identificadores individuales",
            "Mide oferta registrada, no demanda efectiva",
            "Comparabilidad territorial no implica causalidad",
            "El denominador corresponde a ocupados, no a PEA",
            "Taylor y agrupacion provincial son distintos",
            "El regresor turistico varia entre 24 provincias",
            "No constituye prerregistro",
            "Actualizar resultados, discusion y conclusiones"
        )
        
    )
    
    cat("\n===== ACTIVIDADES DEL ISSUE #1 =====\n")
    
    print(
        actividades[, c(
            "numero", "actividad", "estado"
        )],
        row.names = FALSE
    )
    
    guardar(
        actividades,
        "matriz_actividades_issue1_39.csv"
    )
    
    # ===================================================
    # 8. ACTUALIZAR LIMITACIONES
    # ===================================================
    
    limitaciones <- data.frame(
        
        limitacion = c(
            "Concordancia poblacional oficial",
            "CR2 linealizado del coeficiente turistico",
            "CR2 directo mediante GLM convencional",
            "CR2 del efecto marginal promedio",
            "Fecha efectiva de extraccion del catastro",
            "Lectura integral de los articulos",
            "Permisos de redistribucion de microdatos",
            "Reproduccion en otro equipo fisico",
            "Identificacion causal",
            "Sensibilidad a Pichincha",
            "Prerregistro de la especificacion",
            "Actualizacion integral del manuscrito",
            "Advertencia historica de sincronizacion renv",
            "Conservacion de scripts de auditoria 32 a 36"
        ),
        
        estado = c(
            "Resuelta",
            "Resuelta bajo varianza de trabajo",
            "No reproducido exactamente",
            "No calculado",
            "Pendiente",
            "Pendiente",
            "Pendiente",
            "Pendiente",
            "Limitacion del estudio",
            "Limitacion del estudio",
            "No realizado",
            "Pendiente",
            "Pendiente de comprobacion",
            "Pendiente de inventario"
        ),
        
        evidencia = c(
            "48 de 48 cifras coincidentes",
            paste("Valor p:", cr2$p_valor),
            "Comparacion simulada 38B-2",
            "CR2 calculado para coeficiente logit",
            "Publicacion y fechas internas verificadas",
            "50 articulos contrastados parcialmente",
            "Requiere confirmacion de las condiciones de uso",
            "Reproduccion independiente en el mismo equipo",
            "Estudio observacional transversal",
            "Robustez y apalancamiento provincial",
            "Especificacion consolidada retrospectivamente",
            "Paso 40",
            "Versiones de paquetes concordantes",
            "Verificar existencia de procedimientos completos"
        )
        
    )
    
    cat("\n===== LIMITACIONES ACTUALIZADAS =====\n")
    
    print(
        limitaciones[, c("limitacion", "estado")],
        row.names = FALSE
    )
    
    guardar(
        limitaciones,
        "limitaciones_actualizadas_39.csv"
    )
    
    # ===================================================
    # 9. INVENTARIO DE DOCUMENTACION
    # ===================================================
    
    documentos <- c(
        "documentacion/validacion_poblacional_34b.md",
        "documentacion/validacion_bases_35b.md",
        "documentacion/resolucion_alojamiento_36c.md",
        "documentacion/validacion_diseno_37c.md",
        "documentacion/estrategia_econometrica_38c.md"
    )
    
    inventario <- data.frame(
        archivo = documentos,
        existe = file.exists(documentos)
    )
    
    cat("\n===== DOCUMENTACION METODOLOGICA =====\n")
    
    print(inventario, row.names = FALSE)
    
    guardar(
        inventario,
        "documentacion_issue1_39.csv"
    )
    
    # ===================================================
    # 10. INVENTARIO DE SCRIPTS NUEVOS
    # ===================================================
    
    scripts <- list.files(
        "scripts",
        pattern = "^(32|33|34|35|36|37|38|39).*\\.R$",
        full.names = TRUE
    )
    
    scripts_revision <- data.frame(
        archivo = scripts,
        sintaxis_valida = vapply(
            scripts,
            function(x) {
                
                tryCatch({
                    
                    parse(file = x)
                    
                    TRUE
                    
                }, error = function(e) FALSE)
                
            },
            logical(1)
        )
    )
    
    cat("\n===== SCRIPTS DE AUDITORIA DISPONIBLES =====\n")
    
    print(scripts_revision, row.names = FALSE)
    
    guardar(
        scripts_revision,
        "scripts_issue1_39.csv"
    )
    
    # ===================================================
    # 11. CONTROL DE INTEGRIDAD
    # ===================================================
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    stopifnot(intactos)
    
    # ===================================================
    # 12. GENERAR INFORME METODOLOGICO
    # ===================================================
    
    informe <- c(
        "# Auditoria metodologica del Issue #1",
        "",
        paste("Fecha:", Sys.Date()),
        "",
        "## Alcance",
        "",
        "Validacion de fuentes, reconstruccion, indicador",
        "turistico, diseno muestral y estrategia econometrica.",
        "",
        "La auditoria consolida evidencias previamente",
        "generadas. No constituye una nueva reproduccion",
        "integral desde los archivos originales.",
        "",
        "## Fuentes",
        "",
        "- ENEMDU anual 2025.",
        "- Catastro turistico publicado en febrero de 2025.",
        "- Proyecciones oficiales INEC 2024 y 2025.",
        "- Entradas y salidas internacionales 2025.",
        "",
        "La fecha efectiva de extraccion del catastro",
        "permanece pendiente.",
        "",
        "## Base analitica",
        "",
        "- 334786 registros ENEMDU.",
        "- 161906 registros ocupados.",
        "- 70722 registros de empleo adecuado.",
        "- 91184 registros de otras ocupaciones.",
        "- Cero errores de codificacion detectados.",
        "",
        "La variable dependiente distingue empleo adecuado",
        "de las restantes categorias de ocupacion.",
        "",
        "## Indicador turistico",
        "",
        "IT = registros ratificados distintos / poblacion 2024",
        "multiplicado por 10000.",
        "",
        "Posteriormente se aplica logaritmo natural",
        "y estandarizacion entre las 24 provincias.",
        "",
        "- Registros ratificados distintos: 29318.",
        "- Poblacion 2024: 17966573.",
        "- Concordancia poblacional: 48 de 48.",
        "",
        "El indicador mide intensidad de oferta registrada,",
        "no demanda turistica efectiva.",
        "",
        "Las entradas migratorias no identifican",
        "necesariamente destinos turisticos efectivos.",
        "",
        "## Diseno muestral",
        "",
        "- 150 estratos.",
        "- 7780 UPM anidadas.",
        "- 7630 grados de libertad del diseno.",
        "",
        paste(
            "Empleo adecuado ponderado:",
            round(diseno$adecuado_porcentaje, 6), "%."
        ),
        "",
        "El dominio de ocupados se selecciona despues",
        "de construir el diseno sobre la base completa.",
        "",
        "## Estrategia econometrica",
        "",
        "Logit ponderado con controles de edad, edad",
        "cuadratica, sexo, area y nivel educativo.",
        "",
        "El indicador turistico varia entre provincias.",
        "",
        paste(
            "Coeficiente turistico:",
            cr2$coeficiente
        ),
        paste(
            "Efecto marginal promedio:",
            principal$efecto_marginal_pp, "pp."
        ),
        "",
        paste(
            "Error estandar CR2 linealizado:",
            cr2$error_estandar
        ),
        paste(
            "Grados de libertad Satterthwaite:",
            cr2$grados_libertad
        ),
        paste(
            "Valor p CR2:",
            cr2$p_valor
        ),
        "",
        paste(
            "IC95 CR2:",
            cr2$ic95_inferior,
            "a",
            cr2$ic95_superior
        ),
        "",
        "CR2 utiliza una varianza de trabajo identidad",
        "en la escala transformada del logit.",
        "",
        "No equivale exactamente al CR2 directo del GLM",
        "ni sustituye la inferencia del diseno muestral.",
        "",
        "## Interpretacion",
        "",
        "La asociacion estimada es positiva, pero su",
        "significancia al 5% depende de la inferencia.",
        "",
        "Taylor y HC1 permiten rechazar la hipotesis nula;",
        "CR2 linealizado y CV3J no permiten rechazarla.",
        "",
        "Los resultados son sensibles a Pichincha",
        "y a la definicion restringida de alojamiento.",
        "",
        "No se establecen relaciones causales.",
        "",
        "## Actividades",
        ""
    )
    
    for (i in seq_len(nrow(actividades))) {
        
        informe <- c(
            informe,
            paste0(
                i, ". ",
                actividades$actividad[i],
                ": ",
                actividades$estado[i],
                "."
            ),
            paste(
                "   Evidencia:",
                actividades$evidencia[i]
            ),
            paste(
                "   Observacion:",
                actividades$observacion[i]
            ),
            ""
        )
        
    }
    
    informe <- c(
        informe,
        "## Limitaciones actualizadas",
        ""
    )
    
    for (i in seq_len(nrow(limitaciones))) {
        
        informe <- c(
            informe,
            paste0(
                "- ",
                limitaciones$limitacion[i],
                ": ",
                limitaciones$estado[i],
                "."
            )
        )
        
    }
    
    informe <- c(
        informe,
        "",
        "## Resultado de auditoria",
        "",
        paste(
            "Grupos de evidencia correctos:",
            sum(controles$correcto),
            "de", nrow(controles)
        ),
        "",
        paste(
            "Archivos protegidos intactos:",
            intactos
        ),
        "",
        "La auditoria computacional fue satisfactoria.",
        "",
        "El cierre formal del Issue #1 requiere incorporar",
        "las evidencias al manuscrito y evaluar los",
        "pendientes metodologicos y documentales.",
        "",
        "No se modificaron las bases ni las estimaciones."
    )
    
    writeLines(
        enc2utf8(informe),
        "documentacion/auditoria_metodologica_issue1_39.md",
        useBytes = TRUE
    )
    
    # ===================================================
    # 13. RESUMEN FINAL
    # ===================================================
    
    cat("\n===== RESUMEN FINAL =====\n")
    
    cat(
        "Grupos de evidencia correctos:",
        sum(controles$correcto),
        "de", nrow(controles), "\n"
    )
    
    cat(
        "Actividades documentadas:",
        nrow(actividades), "de 9\n"
    )
    
    cat(
        "Documentos metodologicos disponibles:",
        sum(inventario$existe),
        "de", nrow(inventario), "\n"
    )
    
    cat(
        "Scripts con sintaxis valida:",
        sum(scripts_revision$sintaxis_valida),
        "de", nrow(scripts_revision), "\n"
    )
    
    cat(
        "Metodos de inferencia consolidados:",
        nrow(inferencia), "\n"
    )
    
    cat(
        "Archivos protegidos intactos:",
        intactos, "\n"
    )
    
    cat("\n====================================\n")
    
    if (
        all(controles$correcto) &&
        all(inventario$existe) &&
        all(scripts_revision$sintaxis_valida) &&
        intactos
    ) {
        
        cat("AUDITORIA METODOLOGICA 39 CORRECTA\n")
        cat("PENDIENTE INTEGRACION AL MANUSCRITO\n")
        
    } else {
        
        cat("AUDITORIA 39 REQUIERE REVISION DOCUMENTAL\n")
        
    }
    
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se ejecutaron regresiones.\n")
    cat("No se modifico renv.lock.\n")
    cat("No se reemplazaron las tablas finales.\n")
    cat("No se publicaron cambios en GitHub.\n")
    
}

auditar_39()
