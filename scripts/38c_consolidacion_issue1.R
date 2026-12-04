auditar_38c <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    cat("\n====================================\n")
    cat("38C. CONSOLIDACION ECONOMETRICA\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. PROTEGER ARCHIVOS EXISTENTES
    # ===================================================
    
    protegidos <- c(
        "renv.lock",
        "datos/procesados/base_modelos_ocupados.rds",
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/modelos_econometricos_10.rds",
        "scripts/10_modelos_econometricos.R",
        "scripts/11_pruebas_robustez.R",
        "scripts/38_inferencia_cr2_issue1.R",
        "scripts/38b2_inferencia_cr2_issue1.R",
        list.files(
            "resultados/tablas/finales",
            pattern = "\\.csv$",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    # ===================================================
    # 2. RECUPERAR VALIDACIONES CR2
    # ===================================================
    
    cr2 <- read.csv(
        file.path(carpeta, "resultado_cr2_38b.csv")
    )
    
    controles_cr2 <- read.csv(
        file.path(carpeta, "controles_38b.csv")
    )
    
    externos <- read.csv(
        file.path(
            carpeta,
            "controles_externos_cr2_38b2.csv"
        )
    )
    
    prueba <- read.csv(
        file.path(
            carpeta,
            "prueba_numerica_cr2_38b.csv"
        )
    )
    
    comparacion <- read.csv(
        file.path(carpeta, "comparacion_cr2_38b2.csv")
    )
    
    diagnostico <- read.csv(
        file.path(carpeta, "diagnostico_provincial_38b.csv")
    )
    
    V <- as.matrix(
        read.csv(
            file.path(carpeta, "matriz_cr2_38b.csv"),
            row.names = 1,
            check.names = FALSE
        )
    )
    
    stopifnot(
        nrow(cr2) == 1,
        nrow(controles_cr2) == 10,
        all(controles_cr2$correcto),
        nrow(externos) == 5,
        all(externos$correcto),
        nrow(prueba) == 2,
        all(prueba$coincide),
        all(dim(V) == c(10, 10)),
        all(is.finite(V)),
        "indice_turistico" %in% rownames(V),
        "indice_turistico" %in% colnames(V)
    )
    
    cat("Validacion interna: 2 de 2\n")
    cat("Validacion externa: 5 de 5\n")
    cat("Controles CR2: 10 de 10\n")
    
    # ===================================================
    # 3. VALIDAR SCRIPT GUARDADO
    # ===================================================
    
    expresiones <- parse(
        file = "scripts/38b2_inferencia_cr2_issue1.R"
    )
    
    entorno <- new.env(parent = globalenv())
    
    # Evaluar solamente la definicion de la funcion.
    # No ejecutar las regresiones.
    
    eval(
        expresiones[[1]],
        envir = entorno
    )
    
    script_valido <- (
        length(expresiones) == 2 &&
            exists(
                "auditar_38b2",
                envir = entorno,
                inherits = FALSE
            )
    )
    
    if (script_valido) {
        
        script_valido <- (
            is.function(entorno$auditar_38b2) &&
                identical(
                    expresiones[[2]],
                    quote(auditar_38b2())
                )
        )
        
    }
    
    cat("\nEstructura del script valido:",
        script_valido, "\n")
    
    # ===================================================
    # 4. VALIDAR MATRIZ DE COVARIANZA CR2
    # ===================================================
    
    simetria <- max(
        abs(V - t(V))
    )
    
    valores_propios <- eigen(
        (V + t(V)) / 2,
        symmetric = TRUE,
        only.values = TRUE
    )$values
    
    se_matriz <- sqrt(
        V["indice_turistico", "indice_turistico"]
    )
    
    cat("\n===== MATRIZ DE COVARIANZA =====\n")
    
    cat("Dimension:", dim(V), "\n")
    
    cat("Diferencia de simetria:", simetria, "\n")
    
    cat("Valor propio minimo:",
        min(valores_propios), "\n")
    
    cat("Error estandar desde matriz:",
        se_matriz, "\n")
    
    # ===================================================
    # 5. VERIFICAR ESTADISTICOS CR2
    # ===================================================
    
    beta <- cr2$coeficiente
    
    se <- cr2$error_estandar
    
    gl <- cr2$grados_libertad
    
    estadistico <- beta / se
    
    p_recalculado <- 2 * pt(
        -abs(estadistico),
        df = gl
    )
    
    ic_recalculado <- beta +
        c(-1, 1) * qt(0.975, gl) * se
    
    or_recalculado <- exp(beta)
    
    or_ic <- exp(ic_recalculado)
    
    verificacion <- data.frame(
        indicador = c(
            "Error estandar",
            "Valor p",
            "IC inferior",
            "IC superior",
            "Odds ratio",
            "OR inferior",
            "OR superior"
        ),
        
        guardado = c(
            cr2$error_estandar,
            cr2$p_valor,
            cr2$ic95_inferior,
            cr2$ic95_superior,
            cr2$odds_ratio,
            cr2$or_inferior,
            cr2$or_superior
        ),
        
        recalculado = c(
            se_matriz,
            p_recalculado,
            ic_recalculado,
            or_recalculado,
            or_ic
        )
    )
    
    verificacion$diferencia <- (
        verificacion$guardado -
            verificacion$recalculado
    )
    
    verificacion$coincide <- (
        abs(verificacion$diferencia) < 1e-8
    )
    
    cat("\n===== VERIFICACION CR2 =====\n")
    
    print(
        verificacion,
        row.names = FALSE,
        digits = 10
    )
    
    # ===================================================
    # 6. RECUPERAR RESULTADOS HISTORICOS
    # ===================================================
    
    historico <- read.csv(
        "resultados/tablas/finales/T10_inferencia_modelo_principal.csv"
    )
    
    cat("\n===== INFERENCIA HISTORICA =====\n")
    
    print(historico, row.names = FALSE)
    
    robustez <- read.csv(
        "resultados/tablas/finales/T08_robustez.csv"
    )
    
    cat("\n===== PRUEBAS DE ROBUSTEZ HISTORICAS =====\n")
    
    print(robustez, row.names = FALSE)
    
    # Referencias numericas de las auditorias anteriores.
    # No se sobrescribe la tabla T10.
    
    inferencia <- data.frame(
        
        metodo = c(
            "Taylor",
            "HC1 provincial",
            "CR2 linealizado - Satterthwaite",
            "Jackknife provincial"
        ),
        
        coeficiente = c(
            0.28502347,
            0.28502347,
            beta,
            0.28502347
        ),
        
        error_estandar = c(
            0.033237999,
            0.081225883,
            se,
            0.2011199
        ),
        
        p_valor = c(
            1.185132e-17,
            0.001886112,
            cr2$p_valor,
            0.169834
        ),
        
        fuente = c(
            "Auditoria historica",
            "Auditoria historica",
            "Calculo validado 38B-2",
            "Auditoria historica"
        )
    )
    
    inferencia$significativo_5pct <- (
        inferencia$p_valor < 0.05
    )
    
    inferencia$significativo_10pct <- (
        inferencia$p_valor < 0.10
    )
    
    inferencia$estadistico <- (
        inferencia$coeficiente /
            inferencia$error_estandar
    )
    
    inferencia$se_relativo_taylor <- (
        inferencia$error_estandar /
            inferencia$error_estandar[1]
    )
    
    cat("\n===== COMPARACION CONSOLIDADA =====\n")
    
    print(
        inferencia,
        row.names = FALSE,
        digits = 8
    )
    
    # ===================================================
    # 7. VALIDAR APALANCAMIENTO PROVINCIAL
    # ===================================================
    
    diagnostico <- diagnostico[
        order(
            diagnostico$leverage_maximo,
            decreasing = TRUE
        ),
    ]
    
    suma_leverage <- sum(
        diagnostico$leverage_total
    )
    
    cat("\n===== DIAGNOSTICO TERRITORIAL =====\n")
    
    cat("Provincias:", nrow(diagnostico), "\n")
    
    cat("Observaciones:",
        sum(diagnostico$observaciones), "\n")
    
    cat("Suma del apalancamiento:",
        suma_leverage, "\n")
    
    cat("Provincia de mayor apalancamiento:",
        diagnostico$provincia[1], "\n")
    
    cat("Apalancamiento maximo:",
        diagnostico$leverage_maximo[1], "\n")
    
    cat("Grados de libertad Satterthwaite:",
        gl, "\n")
    
    # ===================================================
    # 8. VALIDAR CONCORDANCIA EXTERNA
    # ===================================================
    
    fila_trabajo <- comparacion[
        comparacion$metodo ==
            "clubSandwich modelo de trabajo",
    ]
    
    stopifnot(nrow(fila_trabajo) == 1)
    
    concordancia_externa <- (
        fila_trabajo$diferencia_matriz < 1e-7 &&
            fila_trabajo$diferencia_se < 1e-7 &&
            fila_trabajo$diferencia_gl < 1e-7
    )
    
    # ===================================================
    # 9. CONTROLES DEFINITIVOS
    # ===================================================
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    controles <- data.frame(
        
        control = c(
            "Validacion matricial interna",
            "Validacion externa del modelo de trabajo",
            "Controles CR2 anteriores",
            "Script guardado con estructura valida",
            "Matriz de covarianza simetrica",
            "Matriz semidefinida positiva",
            "Estadisticos CR2 recalculados",
            "161906 observaciones",
            "24 provincias",
            "10 parametros",
            "Coeficiente historico concordante",
            "Diagnostico provincial completo",
            "Suma de leverage igual al rango",
            "Ajustes provinciales no singulares",
            "Archivos protegidos intactos"
        ),
        
        correcto = c(
            all(prueba$coincide),
            
            all(externos$correcto) &&
                concordancia_externa,
            
            all(controles_cr2$correcto),
            
            script_valido,
            
            simetria < 1e-10,
            
            min(valores_propios) >= -1e-10,
            
            all(verificacion$coincide),
            
            cr2$observaciones == 161906,
            
            cr2$provincias == 24,
            
            cr2$parametros == 10,
            
            abs(beta - 0.28502347) < 1e-6,
            
            nrow(diagnostico) == 24 &&
                !anyDuplicated(diagnostico$provincia) &&
                sum(diagnostico$observaciones) == 161906,
            
            abs(suma_leverage - 10) < 1e-7,
            
            all(
                diagnostico$eigen_minimo_ajuste > 1e-10
            ),
            
            intactos
        )
        
    )
    
    # ===================================================
    # 10. GUARDAR EVIDENCIAS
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
        inferencia,
        "inferencia_consolidada_38c.csv"
    )
    
    guardar(
        verificacion,
        "verificacion_estadisticos_38c.csv"
    )
    
    guardar(
        controles,
        "controles_38c.csv"
    )
    
    guardar(
        data.frame(
            valor_propio = valores_propios
        ),
        "valores_propios_cr2_38c.csv"
    )
    
    # ===================================================
    # 11. DOCUMENTAR ESTRATEGIA ECONOMETRICA
    # ===================================================
    
    if (all(controles$correcto)) {
        
        documento <- c(
            
            "# Estrategia econometrica definitiva",
            "",
            paste("Fecha:", Sys.Date()),
            "",
            "## Especificacion principal",
            "",
            "Modelo logit ponderado para la probabilidad",
            "de empleo adecuado entre personas ocupadas.",
            "",
            "Variable dependiente: calidad_empleo.",
            "Variable explicativa principal: indice_turistico.",
            "Controles: edad, edad al cuadrado, sexo,",
            "area de residencia y nivel educativo.",
            "",
            "La especificacion se consolido durante la revision",
            "metodologica. No constituye un prerregistro.",
            "",
            "## Unidad de analisis",
            "",
            "161906 registros individuales ocupados.",
            "24 provincias.",
            "",
            "El resultado laboral varia individualmente.",
            "El indicador turistico varia provincialmente.",
            "",
            "## Inferencia",
            "",
            "- Linealizacion de Taylor para el diseno muestral.",
            "- HC1 agrupado por provincia.",
            "- CR2 sobre el modelo linealizado de trabajo.",
            "- Jackknife mediante exclusion provincial.",
            "",
            "CR2 utiliza una varianza de trabajo identidad",
            "en la escala transformada del logit ponderado.",
            "",
            "La implementacion reducida fue validada mediante",
            "matrices completas y clubSandwich 0.7.0 aplicado",
            "al modelo lineal de trabajo equivalente.",
            "",
            "No es una reproduccion exacta del CR2 directo",
            "sobre GLM, ni sustituye el diseno muestral complejo.",
            "",
            "## Resultados CR2",
            "",
            paste("Coeficiente:", beta),
            paste("Error estandar:", se),
            paste("Grados de libertad:", gl),
            paste("Valor p:", cr2$p_valor),
            paste("IC inferior:", cr2$ic95_inferior),
            paste("IC superior:", cr2$ic95_superior),
            paste("Odds ratio:", cr2$odds_ratio),
            "",
            "## Interpretacion",
            "",
            "El coeficiente turistico estimado es positivo.",
            "La significancia al 5% no es robusta frente a",
            "todos los metodos de inferencia considerados.",
            "",
            "CR2 y jackknife incluyen cero en el intervalo",
            "de confianza del coeficiente turistico al 95%.",
            "",
            "No se debe interpretar la ausencia de significancia",
            "como evidencia de ausencia de asociacion.",
            "",
            "## Efectos marginales",
            "",
            "El efecto marginal promedio historico del modelo",
            "principal es de aproximadamente 5.31 pp.",
            "",
            "El resultado CR2 calculado corresponde al coeficiente",
            "logit, no al efecto marginal promedio.",
            "",
            "No se atribuye al efecto marginal el valor p de CR2",
            "obtenido para el coeficiente.",
            "",
            "## Sensibilidad territorial",
            "",
            paste(
                "Provincia de mayor apalancamiento:",
                diagnostico$provincia[1]
            ),
            paste(
                "Apalancamiento maximo:",
                diagnostico$leverage_maximo[1]
            ),
            "",
            "Los resultados previos muestran sensibilidad",
            "a la exclusion de Pichincha y a la restriccion",
            "del indicador a establecimientos de alojamiento.",
            "",
            "## Alcance",
            "",
            "Investigacion observacional de corte transversal.",
            "Resultados asociativos, no causales.",
            "",
            "No se descarta endogeneidad ni conf for omitidas.",
            "La variable turistica mide oferta registrada,",
            "no demanda efectiva, ingresos ni gasto turistico.",
            "",
            "No se seleccionan modelos buscando significancia.",
            "",
            "## Reproducibilidad",
            "",
            "Script definitivo: 38b2_inferencia_cr2_issue1.R.",
            "Script de consolidacion: 38c_consolidacion_issue1.R.",
            "",
            "Se conserva el historial de los intentos anteriores.",
            "El script 38b2 fue ejecutado satisfactoriamente,",
            "aunque dump emitio una advertencia de deparse.",
            "",
            "Validaciones internas: 2 de 2.",
            "Validaciones externas: 5 de 5.",
            "Controles de calculo CR2: 10 de 10.",
            "Controles de consolidacion: 15 de 15.",
            "",
            "Las bases, tablas finales y renv.lock permanecen intactos."
            
        )
        
        documento <- sub(
            "conf for omitidas",
            "confusores omitidos",
            documento,
            fixed = TRUE
        )
        
        writeLines(
            enc2utf8(documento),
            "documentacion/estrategia_econometrica_38c.md",
            useBytes = TRUE
        )
        
    }
    
    # ===================================================
    # 12. RESUMEN FINAL
    # ===================================================
    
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
        
        cat("CONSOLIDACION ECONOMETRICA 38C CORRECTA\n")
        
    } else {
        
        cat("CONSOLIDACION REQUIERE REVISION\n")
        
    }
    
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se ejecutaron regresiones.\n")
    cat("No se reemplazaron las tablas finales.\n")
    
}

auditar_38c()
