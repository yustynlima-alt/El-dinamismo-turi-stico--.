auditar_40e4a <-
function() {
    
    cat("\n====================================\n")
    cat("40E-4A. CORRECCION EDITORIAL\n")
    cat("====================================\n")
    
    A <- "resultados/auditoria"
    
    ruta <- "scripts/14_integracion_quarto.R"
    
    leer <- function(p) {
        readLines(p, encoding = "UTF-8", warn = FALSE)
    }
    
    escribir <- function(x, p) {
        writeLines(enc2utf8(x), p, useBytes = TRUE)
    }
    
    # ===================================================
    # 1. PROTEGER RESULTADOS ECONOMETRICOS
    # ===================================================
    
    protegidos <- c(
        "renv.lock",
        "datos/procesados/base_modelos_ocupados.rds",
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/modelos_econometricos_10.rds",
        "datos/procesados/turismo_indice_provincial.rds",
        list.files(
            "resultados/tablas/finales",
            full.names = TRUE
        ),
        list.files(
            "resultados/graficos/finales",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    # ===================================================
    # 2. RESPALDAR MANUSCRITO Y GENERADOR
    # ===================================================
    
    archivos <- c(
        ruta,
        "_quarto.yml",
        "index.qmd",
        "references.qmd",
        "references.bib",
        list.files(
            "capitulos",
            pattern = "\\.qmd$",
            full.names = TRUE
        ),
        "documentacion/integracion_quarto_14.md",
        "resultados/auditoria/salidas_script_14.csv"
    )
    
    stopifnot(all(file.exists(archivos)))
    
    respaldo <- tempfile(
        "antes_40E4A_",
        tmpdir = "respaldo"
    )
    
    dir.create(respaldo, recursive = TRUE)
    
    for (p in archivos) {
        
        destino <- file.path(respaldo, p)
        
        dir.create(
            dirname(destino),
            recursive = TRUE,
            showWarnings = FALSE
        )
        
        stopifnot(
            file.copy(p, destino, overwrite = FALSE)
        )
        
    }
    
    stopifnot(
        identical(
            unname(tools::md5sum(archivos)),
            unname(tools::md5sum(
                file.path(respaldo, archivos)
            ))
        )
    )
    
    cat("Respaldo verificado:", respaldo, "\n")
    
    bib_original <- leer("references.bib")
    
    marco_original <- leer(
        "capitulos/marco_teorico.qmd"
    )
    
    disc_original <- leer(
        "capitulos/discusion.qmd"
    )
    
    resultados_original <- leer(
        "capitulos/resultados.qmd"
    )
    
    # Restaurar fuentes si falla la actualizacion
    
    completado <- FALSE
    
    on.exit({
        
        if (!completado) {
            
            for (p in archivos) {
                file.copy(
                    file.path(respaldo, p),
                    p,
                    overwrite = TRUE
                )
            }
            
            cat("\nFuentes anteriores restauradas.\n")
            
        }
        
    }, add = TRUE)
    
    # ===================================================
    # 3. CORRECCIONES GRAMATICALES
    # ===================================================
    
    pares_marco <- c(
        
        "@quintana2024 analiza" =
            "@quintana2024 analizan",
        
        "@gordillo2023 aborda" =
            "@gordillo2023 abordan",
        
        "@ribeiro2024 vincula" =
            "@ribeiro2024 vinculan",
        
        "@reinoso2025 contextualiza" =
            "@reinoso2025 contextualizan",
        
        "@lopez2024 describe" =
            "@lopez2024 describen",
        
        "@roque2026 relaciona indicadores turísticos con el PIB real y reconoce" =
            "@roque2026 relacionan indicadores turísticos con el PIB real y reconocen",
        
        "@burbano2021 examina" =
            "@burbano2021 examinan",
        
        "@aucancela2025 estudia" =
            "@aucancela2025 estudian",
        
        "@castro2024 describe" =
            "@castro2024 describen",
        
        "@alpes_empleo examina" =
            "@alpes_empleo examinan",
        
        "@grecia_regional estudia" =
            "@grecia_regional estudian",
        
        "@pena2020 examina los ODS 5 y 8 en la Unión Europea y documenta" =
            "@pena2020 examinan los ODS 5 y 8 en la Unión Europea y documentan",
        
        "@rimini_temporales estudia" =
            "@rimini_temporales estudian",
        
        "@subsectores_ingresos examina" =
            "@subsectores_ingresos examinan",
        
        "@alcivar2020 documenta" =
            "@alcivar2020 documentan",
        
        "@atraccion_hotel encuentra" =
            "@atraccion_hotel encuentran",
        
        "@calidad_desempaquetada distingue" =
            "@calidad_desempaquetada distinguen",
        
        "@cruceros_calidad reporta" =
            "@cruceros_calidad reportan",
        
        "@carriel_informalidad reporta" =
            "@carriel_informalidad reportan",
        
        "@hernandez_genero estudia indicadores agregados de igualdad de género en Sudamérica y encuentra" =
            "@hernandez_genero estudian indicadores agregados de igualdad de género en Sudamérica y encuentran",
        
        "@linthon2024 muestra" =
            "@linthon2024 muestran",
        
        "@casado2016 relaciona" =
            "@casado2016 relacionan",
        
        "@genero_indice identifica" =
            "@genero_indice identifican",
        
        "@sudamerica_mujeres analiza" =
            "@sudamerica_mujeres analizan",
        
        "@vera2026 estudia" =
            "@vera2026 estudian",
        
        "@genero_salarios2023 examina mediante PLS-SEM la relación de los salarios con el capital humano, las condiciones laborales y el mercado, y reporta" =
            "@genero_salarios2023 examinan mediante PLS-SEM la relación de los salarios con el capital humano, las condiciones laborales y el mercado, y reportan",
        
        "@brecha_distribucion muestra" =
            "@brecha_distribucion muestran",
        
        "@cuenca_alojamiento identifica" =
            "@cuenca_alojamiento identifican",
        
        "@brasil_genero documenta" =
            "@brasil_genero documentan",
        
        "@bulchand_calidad resulta especialmente próximo por su análisis regional de calidad laboral, aunque utiliza" =
            "@bulchand_calidad resultan especialmente próximos por su análisis regional de calidad laboral, aunque utilizan"
    )
    
    pares_disc <- c(
        
        "@burbano2021 documenta" =
            "@burbano2021 documentan"
        
    )
    
    aplicar <- function(x, pares) {
        
        for (i in seq_along(pares)) {
            
            anterior <- names(pares)[i]
            
            nuevo <- unname(pares[i])
            
            stopifnot(
                sum(grepl(anterior, x, fixed = TRUE)) == 1
            )
            
            x <- sub(
                anterior,
                nuevo,
                x,
                fixed = TRUE
            )
            
        }
        
        x
        
    }
    
    marco_esperado <- aplicar(
        marco_original,
        pares_marco
    )
    
    disc_esperada <- aplicar(
        disc_original,
        pares_disc
    )
    
    # ===================================================
    # 4. CORREGIR TITULO BIBLIOGRAFICO
    # ===================================================
    
    anterior_bib <- "k- -prototypess"
    
    nuevo_bib <- "k-prototypes"
    
    stopifnot(
        sum(grepl(
            anterior_bib,
            bib_original,
            fixed = TRUE
        )) == 1
    )
    
    bib_esperada <- sub(
        anterior_bib,
        nuevo_bib,
        bib_original,
        fixed = TRUE
    )
    
    # ===================================================
    # 5. MODIFICAR GENERADOR QUARTO
    # ===================================================
    
    codigo <- leer(ruta)
    
    stopifnot(
        !any(grepl(
            "40E4A: correcciones editoriales",
            codigo,
            fixed = TRUE
        ))
    )
    
    # Ampliar columna de empleo adecuado de la Tabla 3
    
    ancho_anterior <- "c(21,31,16,14,18)"
    
    ancho_nuevo <- "c(20,28,15,19,18)"
    
    stopifnot(
        sum(grepl(
            ancho_anterior,
            codigo,
            fixed = TRUE
        )) == 1
    )
    
    codigo <- sub(
        ancho_anterior,
        ancho_nuevo,
        codigo,
        fixed = TRUE
    )
    
    # Insertar correcciones despues de construir los
    # capitulos y antes de escribir los archivos finales.
    
    posicion <- grep(
        "^archivos <- list\\(",
        codigo
    )
    
    stopifnot(length(posicion) == 1)
    
    bloque <- c(
        
        "",
        "# 40E4A: correcciones editoriales",
        
        paste0(
            "pares_marco_40e4 <- ",
            paste(
                capture.output(dput(pares_marco)),
                collapse = "\n"
            )
        ),
        
        paste0(
            "pares_disc_40e4 <- ",
            paste(
                capture.output(dput(pares_disc)),
                collapse = "\n"
            )
        ),
        
        "for(i in seq_along(pares_marco_40e4)) {",
        "  marco <- reemplazar_28e(marco, names(pares_marco_40e4)[i], unname(pares_marco_40e4[i]))",
        "}",
        
        "for(i in seq_along(pares_disc_40e4)) {",
        "  disc <- reemplazar_28e(disc, names(pares_disc_40e4)[i], unname(pares_disc_40e4[i]))",
        "}",
        
        "bib <- reemplazar_28e(bib, 'k- -prototypess', 'k-prototypes')",
        
        ""
        
    )
    
    codigo <- append(
        codigo,
        bloque,
        after = posicion - 1L
    )
    
    # Comprobar sintaxis antes de guardar
    
    invisible(
        parse(text = codigo)
    )
    
    escribir(codigo, ruta)
    
    cat("\nScript 14 corregido correctamente.\n")
    
    # ===================================================
    # 6. REGENERAR MANUSCRITO
    # ===================================================
    
    source(
        ruta,
        local = new.env(parent = globalenv()),
        encoding = "UTF-8"
    )
    
    # ===================================================
    # 7. VALIDAR CORRECCIONES
    # ===================================================
    
    marco_nuevo <- leer(
        "capitulos/marco_teorico.qmd"
    )
    
    disc_nueva <- leer(
        "capitulos/discusion.qmd"
    )
    
    bib_nueva <- leer("references.bib")
    
    resultados_nuevo <- leer(
        "capitulos/resultados.qmd"
    )
    
    # Comparar el contenido de las tablas, excluyendo
    # las lineas que determinan el ancho de columnas.
    
    datos_tablas <- function(x) {
        
        x[
            grepl("^\\|", x) &
                !grepl("^[|:[:space:]-]+$", x)
        ]
        
    }
    
    numero_referencias <- sum(
        grepl(
            "^@[[:alpha:]]+\\{",
            bib_nueva
        )
    )
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    controles <- data.frame(
        
        control = c(
            "Script 14 con sintaxis valida",
            "Correcciones gramaticales del marco",
            "Correcciones gramaticales de discusion",
            "Correccion bibliografica exclusiva",
            "56 referencias conservadas",
            "DOI de Pozo Fonseca conservado",
            "Contenido de tablas conservado",
            "11 tablas",
            "10 figuras",
            "Resultados y bases intactos"
        ),
        
        correcto = c(
            
            is.expression(parse(file = ruta)),
            
            identical(
                marco_nuevo,
                marco_esperado
            ),
            
            identical(
                disc_nueva,
                disc_esperada
            ),
            
            identical(
                bib_nueva,
                bib_esperada
            ),
            
            numero_referencias == 56,
            
            any(grepl(
                "10.47550/RCE/36.1.6",
                bib_nueva,
                fixed = TRUE,
                ignore.case = TRUE
            )),
            
            identical(
                datos_tablas(resultados_original),
                datos_tablas(resultados_nuevo)
            ),
            
            sum(grepl(
                "^\\*\\*Tabla [0-9]+\\.",
                resultados_nuevo
            )) == 11,
            
            sum(grepl(
                "^!\\[",
                resultados_nuevo
            )) == 10,
            
            intactos
            
        )
        
    )
    
    cat("\n===== CONTROLES DEFINITIVOS =====\n")
    
    print(controles, row.names = FALSE)
    
    stopifnot(all(controles$correcto))
    
    write.csv(
        controles,
        file.path(A, "controles_40e4a.csv"),
        row.names = FALSE
    )
    
    cambios <- rbind(
        
        data.frame(
            apartado = "Marco teorico",
            anterior = names(pares_marco),
            nuevo = unname(pares_marco)
        ),
        
        data.frame(
            apartado = "Discusion",
            anterior = names(pares_disc),
            nuevo = unname(pares_disc)
        ),
        
        data.frame(
            apartado = "Bibliografia",
            anterior = anterior_bib,
            nuevo = nuevo_bib
        )
        
    )
    
    write.csv(
        cambios,
        file.path(A, "correcciones_editoriales_40e4a.csv"),
        row.names = FALSE,
        fileEncoding = "UTF-8"
    )
    
    # ===================================================
    # 8. DOCUMENTAR CAMBIOS
    # ===================================================
    
    escribir(
        
        c(
            "# Correcciones editoriales 40E-4A",
            "",
            paste("Fecha:", Sys.Date()),
            "",
            paste(
                "Correcciones gramaticales:",
                length(pares_marco) + length(pares_disc)
            ),
            "",
            "Titulo de Pozo Fonseca corregido a k-prototypes.",
            "Se conserva el DOI 10.47550/RCE/36.1.6.",
            "",
            "Fuente primaria:",
            "https://estudioseconomicos.bce.fin.ec/index.php/RevistaCE/article/download/543/427",
            "",
            "Se amplió la columna Adecuado (%) de la tabla 3.",
            "Los datos de las tablas permanecen intactos.",
            "",
            "Las correcciones se incorporaron al script 14.",
            "",
            "Pendientes: numeracion de paginas, indice,",
            "saltos de tablas, legibilidad de figuras",
            "y revision visual del HTML.",
            "",
            "No se modificaron los modelos ni las bases."
        ),
        
        "documentacion/correcciones_editoriales_40e4a.md"
        
    )
    
    completado <- TRUE
    
    cat("\n===== RESUMEN FINAL =====\n")
    
    cat(
        "Correcciones gramaticales:",
        length(pares_marco) + length(pares_disc),
        "\n"
    )
    
    cat("Referencias:", numero_referencias, "\n")
    
    cat(
        "Controles correctos:",
        sum(controles$correcto),
        "de", nrow(controles), "\n"
    )
    
    cat("Archivos protegidos intactos:", intactos, "\n")
    
    cat("\n====================================\n")
    cat("CORRECCIONES 40E-4A COMPLETADAS\n")
    cat("====================================\n")
    
    cat("No se ejecutaron regresiones.\n")
    cat("No se modificaron las bases.\n")
    cat("No se modifico renv.lock.\n")
    cat("Todavia no se ejecuto quarto render.\n")
    
}

auditar_40e4a()
