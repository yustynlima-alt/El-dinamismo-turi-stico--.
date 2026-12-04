auditar_38b1 <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    cat("\n====================================\n")
    cat("38B-1. DIAGNOSTICO CR2\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. PROTEGER ARCHIVOS EXISTENTES
    # ===================================================
    
    protegidos <- c(
        "renv.lock",
        "scripts/38_inferencia_cr2_issue1.R",
        "datos/procesados/base_modelos_ocupados.rds",
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/modelos_econometricos_10.rds",
        list.files(
            "resultados/tablas/finales",
            pattern = "\\.csv$",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    stopifnot(
        requireNamespace("clubSandwich", quietly = TRUE),
        requireNamespace("sandwich", quietly = TRUE)
    )
    
    cat("\n===== VERSIONES DE PAQUETES =====\n")
    
    print(packageVersion("clubSandwich"))
    print(packageVersion("sandwich"))
    
    # ===================================================
    # 2. RECUPERAR ALGORITMO ANTERIOR SIN EJECUTARLO
    # ===================================================
    
    entorno <- new.env(parent = globalenv())
    
    expresiones <- parse(
        file = "scripts/38_inferencia_cr2_issue1.R"
    )
    
    eval(
        expresiones[[1]],
        envir = entorno
    )
    
    stopifnot(
        exists(
            "auditar_38b",
            envir = entorno,
            inherits = FALSE
        )
    )
    
    instrucciones <- as.list(
        body(entorno$auditar_38b)
    )
    
    posicion <- which(vapply(
        instrucciones,
        
        function(x) {
            
            is.call(x) &&
                length(x) >= 3 &&
                identical(x[[1]], as.name("<-")) &&
                identical(x[[2]], as.name("cr2_reducido"))
            
        },
        
        logical(1)
    ))
    
    stopifnot(length(posicion) == 1)
    
    eval(
        instrucciones[[posicion]],
        envir = entorno
    )
    
    cr2_reducido <- entorno$cr2_reducido
    
    cat("\nAlgoritmo anterior recuperado correctamente.\n")
    
    # ===================================================
    # 3. REPRODUCIR DATOS SIMULADOS
    # ===================================================
    
    set.seed(2025)
    
    prueba <- data.frame(
        grupo = rep(1:12, each = 20),
        x = rnorm(240),
        z = rep(rnorm(12), each = 20),
        w = sample(1:4, 240, replace = TRUE)
    )
    
    prueba$y <- rbinom(
        240,
        size = 1,
        prob = plogis(
            -0.2 + 0.5 * prueba$x + 0.3 * prueba$z
        )
    )
    
    modelo <- glm(
        y ~ x + z,
        data = prueba,
        family = binomial(),
        weights = w,
        control = glm.control(epsilon = 1e-10)
    )
    
    reducido <- cr2_reducido(
        modelo,
        prueba$grupo,
        "z"
    )
    
    # ===================================================
    # 4. MATRICES DEL MODELO DE TRABAJO
    # ===================================================
    
    X <- model.matrix(modelo)
    
    mu <- fitted(modelo)
    
    w <- modelo$prior.weights
    
    v <- mu * (1 - mu)
    
    Xw <- X * sqrt(w * v)
    
    r <- sqrt(w / v) * (modelo$y - mu)
    
    B <- solve(crossprod(Xw))
    
    j <- match("z", colnames(X))
    
    objetivo <- v / w
    
    cat("\n===== RESULTADO REDUCIDO =====\n")
    
    cat(
        "Error estandar:",
        format(reducido$se_cr2, digits = 16),
        "\n"
    )
    
    cat(
        "Grados de libertad:",
        format(reducido$gl, digits = 16),
        "\n"
    )
    
    # ===================================================
    # 5. CLUBSANDWICH CON CONFIGURACION ORIGINAL
    # ===================================================
    
    V_original <- clubSandwich::vcovCR(
        modelo,
        cluster = prueba$grupo,
        type = "CR2",
        inverse_var = TRUE
    )
    
    test_original <- as.data.frame(
        clubSandwich::coef_test(
            modelo,
            vcov = V_original,
            test = "Satterthwaite"
        )
    )
    
    # ===================================================
    # 6. CLUBSANDWICH CON TARGET EXPLICITO
    # ===================================================
    
    V_explicito <- clubSandwich::vcovCR(
        modelo,
        cluster = prueba$grupo,
        type = "CR2",
        target = objetivo,
        inverse_var = TRUE
    )
    
    test_explicito <- as.data.frame(
        clubSandwich::coef_test(
            modelo,
            vcov = V_explicito,
            test = "Satterthwaite"
        )
    )
    
    # ===================================================
    # 7. CLUBSANDWICH CON MATRIZ BREAD EXACTA
    # ===================================================
    
    escala <- attr(V_original, "v_scale")
    
    stopifnot(
        length(escala) == 1,
        is.finite(escala),
        escala > 0
    )
    
    V_bread <- clubSandwich::vcovCR(
        modelo,
        cluster = prueba$grupo,
        type = "CR2",
        target = objetivo,
        inverse_var = TRUE,
        form = escala * B
    )
    
    test_bread <- as.data.frame(
        clubSandwich::coef_test(
            modelo,
            vcov = V_bread,
            test = "Satterthwaite"
        )
    )
    
    # ===================================================
    # 8. MODELO LINEAL DE TRABAJO EQUIVALENTE
    # ===================================================
    
    # Representacion lineal local del logit.
    # No reemplaza el modelo econometrico principal.
    
    respuesta_trabajo <- drop(
        Xw %*% coef(modelo)
    ) + r
    
    modelo_trabajo <- lm(
        respuesta_trabajo ~ 0 + Xw
    )
    
    V_trabajo <- clubSandwich::vcovCR(
        modelo_trabajo,
        cluster = prueba$grupo,
        type = "CR2",
        target = rep(1, nrow(Xw)),
        inverse_var = TRUE
    )
    
    test_trabajo <- as.data.frame(
        clubSandwich::coef_test(
            modelo_trabajo,
            vcov = V_trabajo,
            test = "Satterthwaite"
        )
    )
    
    # ===================================================
    # 9. COMPARACION COMPLETA
    # ===================================================
    
    extraer_gl <- function(tabla) {
        
        candidatos <- grep(
            "df.*satt|satt.*df",
            names(tabla),
            ignore.case = TRUE,
            value = TRUE
        )
        
        stopifnot(length(candidatos) == 1)
        
        as.numeric(tabla[[candidatos]][j])
        
    }
    
    diferencia_matriz <- function(V) {
        
        max(abs(
            unname(as.matrix(V)) -
                unname(reducido$vcov)
        ))
        
    }
    
    comparacion <- data.frame(
        metodo = c(
            "Algoritmo reducido",
            "clubSandwich GLM original",
            "clubSandwich target explicito",
            "clubSandwich bread exacta",
            "clubSandwich modelo de trabajo"
        ),
        
        error_estandar = c(
            reducido$se_cr2,
            sqrt(V_original[j, j]),
            sqrt(V_explicito[j, j]),
            sqrt(V_bread[j, j]),
            sqrt(V_trabajo[j, j])
        ),
        
        grados_libertad = c(
            reducido$gl,
            extraer_gl(test_original),
            extraer_gl(test_explicito),
            extraer_gl(test_bread),
            extraer_gl(test_trabajo)
        ),
        
        diferencia_maxima_matriz = c(
            0,
            diferencia_matriz(V_original),
            diferencia_matriz(V_explicito),
            diferencia_matriz(V_bread),
            diferencia_matriz(V_trabajo)
        )
    )
    
    comparacion$diferencia_se <- abs(
        comparacion$error_estandar -
            reducido$se_cr2
    )
    
    comparacion$diferencia_gl <- abs(
        comparacion$grados_libertad -
            reducido$gl
    )
    
    comparacion$coincide <- (
        comparacion$diferencia_se < 1e-7 &
            comparacion$diferencia_gl < 1e-7 &
            comparacion$diferencia_maxima_matriz < 1e-7
    )
    
    cat("\n===== COMPARACION DEFINITIVA =====\n")
    
    print(
        comparacion,
        digits = 12,
        row.names = FALSE
    )
    
    # ===================================================
    # 10. DIAGNOSTICAR MATRICES INTERNAS
    # ===================================================
    
    objetivo_paquete <- unlist(
        lapply(
            attr(V_original, "target"),
            diag
        ),
        use.names = FALSE
    )
    
    objetivo_ordenado <- objetivo[
        order(prueba$grupo)
    ]
    
    stopifnot(
        length(objetivo_paquete) ==
            length(objetivo_ordenado)
    )
    
    diagnostico <- data.frame(
        indicador = c(
            "Diferencia target",
            "Diferencia bread",
            "Diferencia coeficientes modelo de trabajo",
            "Diferencia residuos modelo de trabajo",
            "Maximo score absoluto"
        ),
        
        diferencia = c(
            max(abs(
                objetivo_paquete - objetivo_ordenado
            )),
            
            max(abs(
                attr(V_original, "bread") / escala - B
            )),
            
            max(abs(
                coef(modelo_trabajo) - coef(modelo)
            )),
            
            max(abs(
                residuals(modelo_trabajo) - r
            )),
            
            max(abs(crossprod(Xw, r)))
        )
    )
    
    cat("\n===== DIAGNOSTICO INTERNO =====\n")
    
    print(
        diagnostico,
        digits = 12,
        row.names = FALSE
    )
    
    # ===================================================
    # 11. REVISAR VERSION INSTALADA DEL PAQUETE
    # ===================================================
    
    funciones <- c(
        "model_matrix.glm",
        "weightMatrix.glm",
        "targetVariance.glm",
        "v_scale.glm"
    )
    
    cat("\n===== IMPLEMENTACION LOCAL CLUBSANDWICH =====\n")
    
    for (nombre in funciones) {
        
        cat("\nFUNCION:", nombre, "\n")
        
        f <- get0(
            nombre,
            envir = asNamespace("clubSandwich"),
            inherits = FALSE
        )
        
        if (is.function(f)) {
            print(body(f))
        } else {
            cat("Funcion no disponible con este nombre.\n")
        }
        
    }
    
    # ===================================================
    # 12. GUARDAR EVIDENCIAS
    # ===================================================
    
    write.csv(
        comparacion,
        file.path(
            carpeta,
            "comparacion_cr2_38b1.csv"
        ),
        row.names = FALSE
    )
    
    write.csv(
        diagnostico,
        file.path(
            carpeta,
            "diagnostico_cr2_38b1.csv"
        ),
        row.names = FALSE
    )
    
    write.csv(
        data.frame(
            paquete = c(
                "clubSandwich",
                "sandwich"
            ),
            version = c(
                as.character(packageVersion("clubSandwich")),
                as.character(packageVersion("sandwich"))
            )
        ),
        file.path(
            carpeta,
            "versiones_cr2_38b1.csv"
        ),
        row.names = FALSE
    )
    
    # ===================================================
    # 13. CONTROL DE INTEGRIDAD
    # ===================================================
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    stopifnot(intactos)
    
    cat("\n===== RESUMEN FINAL =====\n")
    
    cat(
        "Comparaciones externas concordantes:",
        sum(comparacion$coincide[-1]),
        "de 4\n"
    )
    
    cat(
        "Modelo de trabajo concordante:",
        comparacion$coincide[5], "\n"
    )
    
    cat(
        "Archivos protegidos intactos:",
        intactos, "\n"
    )
    
    cat("\n====================================\n")
    cat("DIAGNOSTICO CR2 38B-1 TERMINADO\n")
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se modifico renv.lock.\n")
    cat("No se ejecutaron modelos con datos reales.\n")
    
}

auditar_38b1()
