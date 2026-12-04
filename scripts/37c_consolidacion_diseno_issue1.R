auditar_37c <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    cat("\n====================================\n")
    cat("37C. VALIDACION DE INTERVALOS\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. PROTEGER ARCHIVOS EXISTENTES
    # ===================================================
    
    protegidos <- c(
        "renv.lock",
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/base_modelos_ocupados.rds",
        "datos/procesados/diseno_enemdu_ocupados.rds",
        "scripts/08_diseno_muestral.R",
        "scripts/37_auditoria_diseno_issue1.R",
        file.path(carpeta, "controles_37b.csv"),
        file.path(carpeta, "resumen_diseno_37b.csv"),
        list.files(
            "resultados/tablas/finales",
            pattern = "\\.csv$",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    # ===================================================
    # 2. RECUPERAR RESULTADOS ANTERIORES
    # ===================================================
    
    anterior <- read.csv(
        file.path(carpeta, "resumen_diseno_37b.csv")
    )
    
    controles37b <- read.csv(
        file.path(carpeta, "controles_37b.csv")
    )
    
    stopifnot(
        nrow(anterior) == 1,
        nrow(controles37b) == 18,
        sum(controles37b$correcto) == 17
    )
    
    pendiente <- which(!controles37b$correcto)
    
    stopifnot(
        length(pendiente) == 1,
        grepl(
            "Intervalo de confianza",
            controles37b$control[pendiente]
        )
    )
    
    # ===================================================
    # 3. RECUPERAR DISENO MUESTRAL GUARDADO
    # ===================================================
    
    diseno <- readRDS(
        "datos/procesados/diseno_enemdu_ocupados.rds"
    )
    
    estimacion <- survey::svymean(
        ~calidad_empleo,
        design = diseno,
        na.rm = FALSE,
        deff = "replace"
    )
    
    porcentaje <- 100 * unname(
        coef(estimacion)[1]
    )
    
    error <- 100 * unname(
        survey::SE(estimacion)[1]
    )
    
    gl <- survey::degf(diseno)
    
    stopifnot(
        gl == 7630,
        abs(porcentaje - anterior$adecuado_porcentaje) < 1e-8,
        abs(error - anterior$error_estandar_pp) < 1e-8
    )
    
    # ===================================================
    # 4. CALCULAR VALORES CRITICOS
    # ===================================================
    
    z <- qnorm(0.975)
    
    t_student <- qt(
        0.975,
        df = gl
    )
    
    ic_normal <- porcentaje +
        c(-1, 1) * z * error
    
    ic_student <- porcentaje +
        c(-1, 1) * t_student * error
    
    ic_guardado <- as.numeric(
        100 * confint(
            estimacion,
            level = 0.95
        )
    )
    
    comparacion <- data.frame(
        metodo = c(
            "Normal",
            "t de Student",
            "confint del objeto guardado",
            "Referencia historica"
        ),
        
        valor_critico = c(
            z,
            t_student,
            NA,
            NA
        ),
        
        inferior = c(
            ic_normal[1],
            ic_student[1],
            ic_guardado[1],
            37.27486
        ),
        
        superior = c(
            ic_normal[2],
            ic_student[2],
            ic_guardado[2],
            39.73417
        )
    )
    
    cat("\n===== INTERVALOS DE CONFIANZA =====\n")
    
    print(
        comparacion,
        row.names = FALSE,
        digits = 10
    )
    
    # ===================================================
    # 5. REVISAR METODO ORIGINAL
    # ===================================================
    
    codigo <- readLines(
        "scripts/08_diseno_muestral.R",
        encoding = "UTF-8",
        warn = FALSE
    )
    
    coincidencias <- grep(
        "confint\\(|qt\\(|qnorm\\(|degf\\(",
        codigo
    )
    
    lineas <- sort(unique(unlist(
        lapply(coincidencias, function(i) {
            seq(
                max(1, i - 2),
                min(length(codigo), i + 5)
            )
        })
    )))
    
    cat("\n===== METODO DEL SCRIPT 08 =====\n")
    
    cat(
        paste0(lineas, ": ", codigo[lineas]),
        sep = "\n"
    )
    
    # ===================================================
    # 6. VALIDAR DIFERENCIAS
    # ===================================================
    
    normal_coincide <- all(
        abs(ic_normal - ic_guardado) < 1e-8
    )
    
    anterior_coincide <- all(
        abs(
            ic_normal -
                c(
                    anterior$ic95_inferior,
                    anterior$ic95_superior
                )
        ) < 1e-8
    )
    
    student_coincide <- all(
        round(ic_student, 5) ==
            c(37.27486, 39.73417)
    )
    
    diferencia_pp <- abs(
        ic_normal - ic_student
    )
    
    cat("\n===== DIFERENCIAS ENTRE METODOS =====\n")
    
    cat(
        "Diferencia limite inferior:",
        diferencia_pp[1], "pp\n"
    )
    
    cat(
        "Diferencia limite superior:",
        diferencia_pp[2], "pp\n"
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
            "7630 grados de libertad",
            "Estimacion puntual conservada",
            "Error estandar conservado",
            "Intervalo normal reproduce confint",
            "Intervalo normal reproduce auditoria 37B",
            "Intervalo t reproduce referencia historica",
            "Archivos protegidos intactos"
        ),
        
        correcto = c(
            gl == 7630,
            
            abs(
                porcentaje - anterior$adecuado_porcentaje
            ) < 1e-8,
            
            abs(
                error - anterior$error_estandar_pp
            ) < 1e-8,
            
            normal_coincide,
            
            anterior_coincide,
            
            student_coincide,
            
            intactos
        )
    )
    
    cat("\n===== CONTROLES COMPLEMENTARIOS =====\n")
    
    print(controles, row.names = FALSE)
    
    write.csv(
        comparacion,
        file.path(carpeta, "intervalos_confianza_37c.csv"),
        row.names = FALSE
    )
    
    write.csv(
        controles,
        file.path(carpeta, "controles_37c.csv"),
        row.names = FALSE
    )
    
    # ===================================================
    # 8. CONSOLIDAR AUDITORIA DEL DISENO
    # ===================================================
    
    consolidado <- controles37b
    
    consolidado$observacion <- "Validado en 37B"
    
    if (all(controles$correcto)) {
        
        consolidado$correcto[pendiente] <- TRUE
        
        consolidado$observacion[pendiente] <-
            "Resuelto en 37C: normal frente a t de Student"
        
    } else {
        
        consolidado$observacion[pendiente] <-
            "Pendiente de revision"
        
    }
    
    write.csv(
        consolidado,
        file.path(carpeta, "controles_consolidados_37.csv"),
        row.names = FALSE
    )
    
    # ===================================================
    # 9. DOCUMENTAR DISENO MUESTRAL
    # ===================================================
    
    if (
        all(controles$correcto) &&
        all(consolidado$correcto)
    ) {
        
        documento <- c(
            "# Validacion definitiva del diseno muestral",
            "",
            paste("Fecha:", Sys.Date()),
            "",
            "## Fuente y estructura",
            "",
            "ENEMDU anual 2025.",
            "",
            "- Registros totales: 334786.",
            "- Dominio de ocupados: 161906.",
            "- Estratos: 150.",
            "- UPM anidadas: 7780.",
            "- Grados de libertad: 7630.",
            "- Estratos con una sola UPM: 0.",
            "",
            "El diseno se construye sobre la base completa",
            "antes de seleccionar el dominio de ocupados.",
            "",
            "Se utilizan estratos, UPM y factores de expansion",
            "anuales, sin dividir los pesos entre doce.",
            "",
            "## Resultados nacionales",
            "",
            paste(
                "Empleo adecuado:",
                round(porcentaje, 8), "%."
            ),
            paste(
                "Error estandar:",
                round(error, 8), "pp."
            ),
            paste(
                "Efecto del diseno WR:",
                anterior$efecto_diseno_wr
            ),
            "",
            "## Resolucion de intervalos de confianza",
            "",
            paste(
                "IC normal:",
                paste(round(ic_normal, 5), collapse = " a ")
            ),
            paste(
                "IC t de Student:",
                paste(round(ic_student, 5), collapse = " a ")
            ),
            "",
            "Ambos intervalos utilizan la misma estimacion",
            "puntual y el mismo error estandar.",
            "",
            "La diferencia se explica numericamente por",
            "el valor critico de cada distribucion.",
            "",
            "Se conserva el intervalo t de Student como",
            "referencia de los resultados historicos.",
            "",
            "## Nivel de variacion",
            "",
            "El resultado laboral varia individualmente.",
            "El indicador turistico varia entre 24 provincias.",
            "",
            "Los grados de libertad muestrales no equivalen",
            "al numero de conglomerados provinciales.",
            "",
            "La inferencia provincial requiere considerar",
            "la dependencia dentro de cada provincia.",
            "",
            "## Validacion computacional",
            "",
            "- Identificadores individuales concordantes.",
            "- Factores de expansion concordantes.",
            "- Controles consolidados: 18 de 18.",
            "- Controles complementarios: 7 de 7.",
            "",
            "No se modificaron las bases, las tablas finales",
            "ni las estimaciones econometricas."
        )
        
        writeLines(
            enc2utf8(documento),
            "documentacion/validacion_diseno_37c.md",
            useBytes = TRUE
        )
        
    }
    
    # ===================================================
    # 10. RESUMEN FINAL
    # ===================================================
    
    cat("\n===== RESUMEN FINAL =====\n")
    
    cat(
        "Controles complementarios:",
        sum(controles$correcto),
        "de", nrow(controles), "\n"
    )
    
    cat(
        "Controles consolidados:",
        sum(consolidado$correcto),
        "de", nrow(consolidado), "\n"
    )
    
    cat("Archivos protegidos intactos:", intactos, "\n")
    
    cat("\n====================================\n")
    
    if (
        all(controles$correcto) &&
        all(consolidado$correcto)
    ) {
        
        cat("VALIDACION DEL DISENO 37C CORRECTA\n")
        
    } else {
        
        cat("VALIDACION REQUIERE REVISION\n")
        
    }
    
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se modifico renv.lock.\n")
    cat("No se ejecutaron modelos econometricos.\n")
    
}

auditar_37c()
