auditar_37b <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    archivo <- "datos/procesados/base_modelos_diseno.rds"
    
    archivo_diseno <- paste0(
        "datos/procesados/",
        "diseno_enemdu_ocupados.rds"
    )
    
    protegidos <- c(
        archivo,
        archivo_diseno,
        "datos/procesados/diseno_enemdu_completo.rds",
        "datos/procesados/base_modelos_ocupados.rds",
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
    cat("37B. VALIDACION DEL DISENO MUESTRAL\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. CONSOLIDAR LA VALIDACION DEL PASO 36
    # ===================================================
    
    c36b <- read.csv(
        file.path(carpeta, "controles_36b.csv")
    )
    
    c36c <- read.csv(
        file.path(carpeta, "controles_36c.csv")
    )
    
    stopifnot(
        nrow(c36b) == 12,
        sum(c36b$correcto) == 11,
        nrow(c36c) == 8,
        all(c36c$correcto)
    )
    
    pendiente <- which(!c36b$correcto)
    
    stopifnot(
        length(pendiente) == 1,
        grepl("144 cifras", c36b$control[pendiente])
    )
    
    consolidado <- c36b
    
    consolidado$correcto[pendiente] <- TRUE
    
    consolidado$observacion <- "Validado en 36B"
    
    consolidado$observacion[pendiente] <-
        "Resuelto en 36C mediante RUC + codigo"
    
    write.csv(
        consolidado,
        file.path(carpeta, "controles_consolidados_36.csv"),
        row.names = FALSE
    )
    
    writeLines(
        c(
            "# Resolucion de la discrepancia de alojamiento",
            "",
            paste("Fecha:", Sys.Date()),
            "",
            "El script 06 define alojamiento_id_ratificado",
            "mediante RUC y codigo de establecimiento.",
            "",
            "Por numero de registro: 5158.",
            "Por RUC y codigo: 5145.",
            "",
            "Manabi presenta una diferencia de un registro.",
            "Pichincha presenta una diferencia de doce registros.",
            "",
            "La auditoria 36C confirma 24 de 24 provincias",
            "y ocho de ocho controles complementarios.",
            "",
            "El contraste inicial comparaba definiciones distintas.",
            "No se modificaron las bases ni las estimaciones.",
            "",
            "El indicador principal mide oferta turistica registrada.",
            "La fecha exacta de extraccion permanece pendiente."
        ),
        "documentacion/resolucion_alojamiento_36c.md"
    )
    
    cat("\nValidacion consolidada paso 36: 12 de 12\n")
    
    # ===================================================
    # 2. CARGAR BASE CON DISENO COMPLETO
    # ===================================================
    
    base <- readRDS(archivo)
    
    requeridas <- c(
        "id_persona",
        "clave_provincia",
        "condact",
        "edad",
        "calidad_empleo",
        "dominio_ocupados",
        "fexp",
        "estrato",
        "upm",
        "indice_turistico"
    )
    
    stopifnot(
        all(requeridas %in% names(base))
    )
    
    # Conservar solo las variables necesarias
    
    base <- as.data.frame(
        base[, requeridas]
    )
    
    numero <- function(x) {
        
        if (inherits(x, "haven_labelled")) {
            x <- haven::zap_labels(x)
        }
        
        if (is.factor(x)) {
            x <- as.character(x)
        }
        
        as.numeric(x)
    }
    
    base$condact <- numero(base$condact)
    base$edad <- numero(base$edad)
    base$fexp <- numero(base$fexp)
    base$calidad_empleo <- numero(base$calidad_empleo)
    
    base$upm <- as.character(
        haven::zap_labels(base$upm)
    )
    
    base$estrato <- as.character(
        haven::zap_labels(base$estrato)
    )
    
    base$clave_provincia <- as.character(
        base$clave_provincia
    )
    
    base$dominio_ocupados <- as.logical(
        base$dominio_ocupados
    )
    
    dominio_calculado <- (
        base$condact %in% 1:6 &
            !is.na(base$edad) &
            base$edad >= 15
    )
    
    stopifnot(
        nrow(base) == 334786,
        
        !anyNA(base$dominio_ocupados),
        
        identical(
            base$dominio_ocupados,
            dominio_calculado
        ),
        
        sum(dominio_calculado) == 161906,
        
        all(is.finite(base$fexp)),
        
        all(base$fexp > 0),
        
        !anyNA(base$upm),
        
        !anyNA(base$estrato),
        
        all(trimws(base$upm) != ""),
        
        all(trimws(base$estrato) != "")
    )
    
    # ===================================================
    # 3. AUDITAR ESTRATOS Y UPM
    # ===================================================
    
    unidades <- unique(
        base[, c("estrato", "upm")]
    )
    
    upm_estrato <- aggregate(
        upm ~ estrato,
        data = unidades,
        FUN = length
    )
    
    names(upm_estrato)[2] <- "cantidad_upm"
    
    estratos_unica_upm <- sum(
        upm_estrato$cantidad_upm == 1
    )
    
    cat("\n===== ESTRUCTURA MUESTRAL =====\n")
    
    cat("Registros totales:", nrow(base), "\n")
    
    cat("Estratos:",
        length(unique(base$estrato)), "\n")
    
    cat("UPM anidadas en estratos:",
        nrow(unidades), "\n")
    
    cat("Estratos con una sola UPM:",
        estratos_unica_upm, "\n")
    
    cat("Provincias:",
        length(unique(base$clave_provincia)), "\n")
    
    # Distribucion de pesos sin exportar microdatos
    
    pesos <- data.frame(
        minimo = min(base$fexp),
        percentil_25 = unname(quantile(base$fexp, 0.25)),
        mediana = median(base$fexp),
        media = mean(base$fexp),
        percentil_75 = unname(quantile(base$fexp, 0.75)),
        maximo = max(base$fexp),
        suma_total = sum(base$fexp),
        suma_ocupados = sum(
            base$fexp[dominio_calculado]
        )
    )
    
    cat("\n===== FACTORES DE EXPANSION =====\n")
    
    print(pesos, row.names = FALSE)
    
    stopifnot(estratos_unica_upm == 0)
    
    # ===================================================
    # 4. RECONSTRUIR DISENO MUESTRAL EN MEMORIA
    # ===================================================
    
    diseno <- survey::svydesign(
        ids = ~upm,
        strata = ~estrato,
        weights = ~fexp,
        data = base,
        nest = TRUE
    )
    
    # Aplicar el dominio despues de definir el diseno
    
    ocupados <- subset(
        diseno,
        dominio_ocupados
    )
    
    cat("\n===== DISENO RECONSTRUIDO =====\n")
    
    cat("Grados de libertad del diseno completo:",
        survey::degf(diseno), "\n")
    
    cat("Grados de libertad del dominio:",
        survey::degf(ocupados), "\n")
    
    # ===================================================
    # 5. ESTIMACION PONDERADA Y PRECISION
    # ===================================================
    
    estimacion <- survey::svymean(
        ~calidad_empleo,
        design = ocupados,
        na.rm = FALSE,
        deff = "replace"
    )
    
    porcentaje <- 100 * unname(
        coef(estimacion)[1]
    )
    
    error <- 100 * unname(
        survey::SE(estimacion)[1]
    )
    
    intervalo <- 100 * confint(
        estimacion,
        level = 0.95
    )
    
    efecto_diseno <- as.numeric(
        survey::deff(estimacion)
    )[1]
    
    cv <- 100 * error / porcentaje
    
    resumen <- data.frame(
        registros_totales = nrow(base),
        registros_ocupados = sum(dominio_calculado),
        estratos = length(unique(base$estrato)),
        upm_anidadas = nrow(unidades),
        estratos_unica_upm = estratos_unica_upm,
        gl_diseno = survey::degf(diseno),
        gl_dominio = survey::degf(ocupados),
        adecuado_porcentaje = porcentaje,
        error_estandar_pp = error,
        ic95_inferior = intervalo[1, 1],
        ic95_superior = intervalo[1, 2],
        efecto_diseno_wr = efecto_diseno,
        coeficiente_variacion_pct = cv
    )
    
    cat("\n===== ESTIMACION NACIONAL =====\n")
    
    print(resumen, row.names = FALSE)
    
    # ===================================================
    # 6. CONTRASTAR CON DISENO GUARDADO
    # ===================================================
    
    guardado <- readRDS(archivo_diseno)
    
    estimacion_guardada <- survey::svymean(
        ~calidad_empleo,
        design = guardado,
        na.rm = FALSE,
        deff = "replace"
    )
    
    contraste <- data.frame(
        indicador = c(
            "Empleo adecuado porcentual",
            "Error estandar en puntos porcentuales",
            "Efecto del diseno WR"
        ),
        
        reconstruido = c(
            porcentaje,
            error,
            efecto_diseno
        ),
        
        guardado = c(
            100 * unname(coef(estimacion_guardada)[1]),
            100 * unname(survey::SE(estimacion_guardada)[1]),
            as.numeric(survey::deff(estimacion_guardada))[1]
        )
    )
    
    contraste$diferencia <- (
        contraste$reconstruido -
            contraste$guardado
    )
    
    contraste$coincide <- (
        abs(contraste$diferencia) < 1e-8
    )
    
    cat("\n===== CONTRASTE CON DISENO GUARDADO =====\n")
    
    print(contraste, row.names = FALSE)
    
    # ===================================================
    # 7. COMPROBAR REGISTROS Y PESOS GUARDADOS
    # ===================================================
    
    ids_coinciden <- NA
    pesos_coinciden <- NA
    
    if (
        is.data.frame(guardado$variables) &&
        "id_persona" %in% names(guardado$variables)
    ) {
        
        ids <- as.character(
            base$id_persona[dominio_calculado]
        )
        
        ids_guardados <- as.character(
            guardado$variables$id_persona
        )
        
        ids_coinciden <- (
            !anyNA(ids_guardados) &&
                !anyDuplicated(ids_guardados) &&
                length(ids) == length(ids_guardados) &&
                setequal(ids, ids_guardados)
        )
        
        if (isTRUE(ids_coinciden)) {
            
            posicion <- match(ids_guardados, ids)
            
            pesos_coinciden <- isTRUE(
                all.equal(
                    base$fexp[dominio_calculado][posicion],
                    as.numeric(weights(guardado)),
                    tolerance = 1e-10,
                    check.attributes = FALSE
                )
            )
            
        }
        
    }
    
    revision_ids <- data.frame(
        identificadores_coinciden = ids_coinciden,
        pesos_coinciden = pesos_coinciden
    )
    
    cat("\n===== IDENTIFICADORES Y PESOS =====\n")
    
    print(revision_ids, row.names = FALSE)
    
    rm(guardado, estimacion_guardada)
    
    gc()
    
    # ===================================================
    # 8. ESTIMACIONES PROVINCIALES
    # ===================================================
    
    provincial <- survey::svyby(
        ~calidad_empleo,
        ~clave_provincia,
        design = ocupados,
        FUN = survey::svymean,
        vartype = c("se", "ci"),
        na.rm = FALSE,
        keep.names = FALSE
    )
    
    provincial <- as.data.frame(provincial)
    
    for (v in setdiff(
        names(provincial),
        "clave_provincia"
    )) {
        
        provincial[[v]] <- 100 * provincial[[v]]
        
    }
    
    provincial <- provincial[
        order(
            provincial$calidad_empleo,
            decreasing = TRUE
        ),
    ]
    
    cat("\n===== EMPLEO ADECUADO PROVINCIAL =====\n")
    
    print(provincial, row.names = FALSE)
    
    # ===================================================
    # 9. VARIACION DEL INDICADOR TURISTICO
    # ===================================================
    
    variacion <- aggregate(
        indice_turistico ~ clave_provincia,
        data = base[dominio_calculado, ],
        FUN = function(x) length(unique(x))
    )
    
    names(variacion)[2] <- "valores_distintos_indice"
    
    cat("\n===== VARIACION TERRITORIAL =====\n")
    
    print(variacion, row.names = FALSE)
    
    cat(
        "Provincias con un unico valor del indice:",
        sum(variacion$valores_distintos_indice == 1),
        "de 24\n"
    )
    
    # ===================================================
    # 10. CONTROLES DEFINITIVOS
    # ===================================================
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    controles <- data.frame(
        control = c(
            "334786 registros totales",
            "161906 registros ocupados",
            "150 estratos",
            "7780 UPM anidadas",
            "Sin estratos de una sola UPM",
            "7630 grados de libertad del diseno completo",
            "Factores de expansion positivos",
            "Suma ponderada de ocupados concordante",
            "Empleo adecuado ponderado concordante",
            "Error estandar concordante",
            "Intervalo de confianza concordante",
            "Efecto del diseno concordante",
            "Diseno guardado concordante",
            "24 estimaciones provinciales finitas",
            "Indice constante dentro de cada provincia",
            "Archivos protegidos intactos"
        ),
        
        correcto = c(
            nrow(base) == 334786,
            
            sum(dominio_calculado) == 161906,
            
            length(unique(base$estrato)) == 150,
            
            nrow(unidades) == 7780,
            
            estratos_unica_upm == 0,
            
            survey::degf(diseno) == 7630,
            
            all(is.finite(base$fexp) & base$fexp > 0),
            
            round(pesos$suma_ocupados) == 8304522,
            
            abs(porcentaje - 38.50451) < 1e-5,
            
            abs(error - 0.6272861) < 1e-5,
            
            all(abs(
                as.numeric(intervalo) -
                    c(37.27486, 39.73417)
            ) < 1e-4),
            
            abs(efecto_diseno - 26.90523) < 1e-3,
            
            isTRUE(all(contraste$coincide)),
            
            nrow(provincial) == 24 &&
                all(is.finite(provincial$calidad_empleo)),
            
            nrow(variacion) == 24 &&
                all(variacion$valores_distintos_indice == 1),
            
            intactos
        )
    )
    
    # Controles adicionales si el objeto conserva IDs
    
    if (!is.na(ids_coinciden)) {
        
        controles <- rbind(
            controles,
            data.frame(
                control = "Identificadores del diseno guardado",
                correcto = ids_coinciden
            )
        )
        
    }
    
    if (!is.na(pesos_coinciden)) {
        
        controles <- rbind(
            controles,
            data.frame(
                control = "Pesos individuales del diseno guardado",
                correcto = pesos_coinciden
            )
        )
        
    }
    
    # ===================================================
    # 11. GUARDAR EVIDENCIA
    # ===================================================
    
    guardar <- function(x, nombre) {
        
        write.csv(
            x,
            file.path(carpeta, nombre),
            row.names = FALSE,
            fileEncoding = "UTF-8"
        )
        
    }
    
    guardar(resumen, "resumen_diseno_37b.csv")
    guardar(pesos, "factores_expansion_37b.csv")
    guardar(contraste, "contraste_diseno_37b.csv")
    guardar(revision_ids, "identificadores_diseno_37b.csv")
    guardar(provincial, "precision_provincial_37b.csv")
    guardar(variacion, "variacion_territorial_37b.csv")
    guardar(controles, "controles_37b.csv")
    
    # ===================================================
    # 12. DOCUMENTAR METODOLOGIA
    # ===================================================
    
    if (all(controles$correcto)) {
        
        writeLines(
            c(
                "# Validacion del diseno muestral",
                "",
                paste("Fecha:", Sys.Date()),
                "",
                "Fuente: ENEMDU anual 2025.",
                "",
                "Diseno probabilistico, estratificado y por conglomerados.",
                "",
                "- Registros totales: 334786.",
                "- Registros ocupados: 161906.",
                "- Estratos: 150.",
                "- UPM anidadas: 7780.",
                "- Grados de libertad del diseno completo: 7630.",
                "",
                "El dominio de ocupados se selecciona despues",
                "de construir el diseno sobre la base completa.",
                "",
                "Se utilizan los factores de expansion anuales.",
                "No se dividen automaticamente entre doce.",
                "",
                paste("Empleo adecuado:", porcentaje, "%."),
                paste("Error estandar:", error, "pp."),
                paste("Efecto del diseno WR:", efecto_diseno),
                "",
                "El indicador turistico varia entre provincias,",
                "no entre individuos de una misma provincia.",
                "",
                "La inferencia agrupada provincial es complementaria",
                "y no equivale a la agrupacion muestral por UPM.",
                "",
                "No se modificaron las bases ni se reestimaron modelos."
            ),
            "documentacion/validacion_diseno_37b.md"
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
    
    cat(
        "\nControles correctos:",
        sum(controles$correcto),
        "de", nrow(controles), "\n"
    )
    
    cat("Archivos protegidos intactos:",
        intactos, "\n")
    
    cat("\n====================================\n")
    
    if (all(controles$correcto)) {
        
        cat("VALIDACION DEL DISENO 37B CORRECTA\n")
        
    } else {
        
        cat("VALIDACION 37B REQUIERE REVISION\n")
        
    }
    
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se ejecutaron modelos econometricos.\n")
    
}

 auditar_37b()
