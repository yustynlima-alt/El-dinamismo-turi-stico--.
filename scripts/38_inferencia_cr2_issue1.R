auditar_38b <-
function() {
    
    carpeta <- "resultados/auditoria"
    
    cat("\n====================================\n")
    cat("38B. INFERENCIA ECONOMETRICA CR2\n")
    cat("====================================\n")
    
    # ===================================================
    # 1. PROTEGER ARCHIVOS
    # ===================================================
    
    archivo <- "datos/procesados/base_modelos_ocupados.rds"
    
    protegidos <- c(
        archivo,
        "datos/procesados/base_modelos_diseno.rds",
        "datos/procesados/modelos_econometricos_10.rds",
        "renv.lock",
        "scripts/10_modelos_econometricos.R",
        "scripts/11_pruebas_robustez.R",
        list.files(
            "resultados/tablas/finales",
            pattern = "\\.csv$",
            full.names = TRUE
        )
    )
    
    stopifnot(all(file.exists(protegidos)))
    
    md5_original <- tools::md5sum(protegidos)
    
    anterior <- read.csv(
        file.path(carpeta, "controles_consolidados_37.csv")
    )
    
    stopifnot(
        nrow(anterior) == 18,
        all(anterior$correcto)
    )
    
    cat("Diseno muestral: 18 de 18 controles.\n")
    
    # ===================================================
    # 2. FUNCION CR2 DE DIMENSION REDUCIDA
    # ===================================================
    
    cr2_reducido <- function(modelo, cluster, termino) {
        
        stopifnot(
            modelo$converged,
            length(cluster) == nobs(modelo),
            !anyNA(cluster)
        )
        
        X <- model.matrix(modelo)
        
        mu <- fitted(modelo)
        
        y <- modelo$y
        
        w <- modelo$prior.weights
        
        v <- mu * (1 - mu)
        
        stopifnot(
            all(is.finite(X)),
            all(is.finite(w) & w > 0),
            all(is.finite(v) & v > 0),
            termino %in% colnames(X)
        )
        
        n <- nrow(X)
        k <- ncol(X)
        
        grupos <- split(
            seq_len(n),
            as.factor(cluster)
        )
        
        G <- length(grupos)
        
        # Matriz de trabajo del logit
        
        Xw <- X * sqrt(w * v)
        
        residuo <- sqrt(w / v) * (y - mu)
        
        # Descomposicion QR para evitar matrices n x n
        
        descomposicion <- qr(
            Xw,
            tol = 1e-10
        )
        
        stopifnot(
            descomposicion$rank == k,
            all(descomposicion$pivot == seq_len(k))
        )
        
        Q <- qr.Q(descomposicion)
        
        R <- qr.R(descomposicion)
        
        Rinv <- backsolve(R, diag(k))
        
        j <- match(termino, colnames(X))
        
        contraste <- rep(0, k)
        
        contraste[j] <- 1
        
        c_transformado <- drop(
            crossprod(Rinv, contraste)
        )
        
        componentes_cr0 <- matrix(0, k, G)
        
        componentes_cr2 <- matrix(0, k, G)
        
        proyecciones <- matrix(0, G, k)
        
        normas <- numeric(G)
        
        diagnostico <- vector("list", G)
        
        # =================================================
        # 3. AJUSTES POR CONGLOMERADO
        # =================================================
        
        for (g in seq_along(grupos)) {
            
            i <- grupos[[g]]
            
            Qg <- Q[i, , drop = FALSE]
            
            H <- crossprod(Qg)
            
            matriz <- diag(k) - H
            
            E <- eigen(
                matriz,
                symmetric = TRUE
            )
            
            stopifnot(
                all(E$values > 1e-10)
            )
            
            ajuste <- E$vectors %*%
                sweep(
                    t(E$vectors),
                    1,
                    sqrt(E$values),
                    "/"
                )
            
            puntuacion <- crossprod(
                Qg,
                residuo[i]
            )
            
            componentes_cr0[, g] <- drop(
                Rinv %*% puntuacion
            )
            
            componentes_cr2[, g] <- drop(
                Rinv %*% ajuste %*% puntuacion
            )
            
            a <- drop(
                ajuste %*% c_transformado
            )
            
            normas[g] <- drop(
                crossprod(a, H %*% a)
            )
            
            proyecciones[g, ] <- drop(H %*% a)
            
            diagnostico[[g]] <- data.frame(
                provincia = names(grupos)[g],
                observaciones = length(i),
                leverage_total = sum(diag(H)),
                leverage_maximo = max(
                    eigen(
                        H,
                        symmetric = TRUE,
                        only.values = TRUE
                    )$values
                ),
                eigen_minimo_ajuste = min(E$values)
            )
            
        }
        
        # =================================================
        # 4. MATRICES DE VARIANZA
        # =================================================
        
        V0 <- tcrossprod(componentes_cr0)
        
        V2 <- tcrossprod(componentes_cr2)
        
        dimnames(V2) <- list(
            colnames(X),
            colnames(X)
        )
        
        # Dos convenciones de correccion HC1
        
        V1 <- V0 * G / (G - 1)
        
        V1_completo <- V1 * (n - 1) / (n - k)
        
        # =================================================
        # 5. GRADOS DE LIBERTAD SATTERTHWAITE
        # =================================================
        
        C <- diag(normas, nrow = G) -
            tcrossprod(proyecciones)
        
        gl <- sum(diag(C))^2 / sum(C^2)
        
        beta <- unname(coef(modelo)[j])
        
        se <- sqrt(V2[j, j])
        
        stopifnot(
            is.finite(gl),
            gl > 0,
            is.finite(se),
            se > 0
        )
        
        estadistico <- beta / se
        
        p <- 2 * pt(
            -abs(estadistico),
            df = gl
        )
        
        intervalo <- beta +
            c(-1, 1) * qt(0.975, gl) * se
        
        list(
            coeficiente = beta,
            se_cr0 = sqrt(V0[j, j]),
            se_hc1 = sqrt(V1[j, j]),
            se_hc1_completo = sqrt(V1_completo[j, j]),
            se_cr2 = se,
            gl = gl,
            p = p,
            inferior = intervalo[1],
            superior = intervalo[2],
            vcov = V2,
            diagnostico = do.call(rbind, diagnostico),
            n = n,
            k = k,
            G = G
        )
        
    }
    
    # ===================================================
    # 6. VALIDACION CON DATOS SIMULADOS PEQUENOS
    # ===================================================
    
    cat("\n===== VALIDACION NUMERICA DEL ALGORITMO =====\n")
    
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
    
    modelo_prueba <- glm(
        y ~ x + z,
        data = prueba,
        family = binomial(),
        weights = w,
        control = glm.control(epsilon = 1e-10)
    )
    
    reducido <- cr2_reducido(
        modelo_prueba,
        prueba$grupo,
        "z"
    )
    
    # Validacion independiente con matrices completas.
    # Solo se utilizan 240 observaciones simuladas.
    
    X <- model.matrix(modelo_prueba)
    
    mu <- fitted(modelo_prueba)
    
    w <- modelo_prueba$prior.weights
    
    v <- mu * (1 - mu)
    
    Xw <- X * sqrt(w * v)
    
    r <- sqrt(w / v) * (modelo_prueba$y - mu)
    
    B <- solve(crossprod(Xw))
    
    H <- Xw %*% B %*% t(Xw)
    
    M <- diag(nrow(Xw)) - H
    
    grupos <- split(
        seq_len(nrow(Xw)),
        prueba$grupo
    )
    
    L <- matrix(
        0,
        nrow = length(grupos),
        ncol = nrow(Xw)
    )
    
    j <- match("z", colnames(X))
    
    for (g in seq_along(grupos)) {
        
        i <- grupos[[g]]
        
        E <- eigen(
            diag(length(i)) - H[i, i, drop = FALSE],
            symmetric = TRUE
        )
        
        A <- E$vectors %*%
            sweep(
                t(E$vectors),
                1,
                sqrt(E$values),
                "/"
            )
        
        L[g, i] <- drop(
            B[j, , drop = FALSE] %*%
                t(Xw[i, , drop = FALSE]) %*%
                A
        )
        
    }
    
    se_directo <- sqrt(sum((L %*% r)^2))
    
    C_directo <- tcrossprod(L %*% M)
    
    gl_directo <- (
        sum(diag(C_directo))^2 /
            sum(C_directo^2)
    )
    
    prueba_numerica <- data.frame(
        indicador = c(
            "Error estandar CR2",
            "Grados de libertad Satterthwaite"
        ),
        
        reducido = c(
            reducido$se_cr2,
            reducido$gl
        ),
        
        directo = c(
            se_directo,
            gl_directo
        )
    )
    
    prueba_numerica$diferencia <- (
        prueba_numerica$reducido -
            prueba_numerica$directo
    )
    
    prueba_numerica$coincide <- (
        abs(prueba_numerica$diferencia) < 1e-7
    )
    
    print(prueba_numerica, row.names = FALSE)
    
    write.csv(
        prueba_numerica,
        file.path(carpeta, "prueba_numerica_cr2_38b.csv"),
        row.names = FALSE
    )
    
    stopifnot(all(prueba_numerica$coincide))
    
    # ===================================================
    # 7. CONTRASTE OPCIONAL CON CLUBSANDWICH
    # ===================================================
    
    paquete_disponible <- requireNamespace(
        "clubSandwich",
        quietly = TRUE
    )
    
    validacion_paquete <- NA
    
    if (paquete_disponible) {
        
        cat("\n===== CONTRASTE CON CLUBSANDWICH =====\n")
        
        V_paquete <- clubSandwich::vcovCR(
            modelo_prueba,
            cluster = prueba$grupo,
            type = "CR2",
            inverse_var = TRUE
        )
        
        prueba_paquete <- clubSandwich::coef_test(
            modelo_prueba,
            vcov = V_paquete,
            test = "Satterthwaite"
        )
        
        print(prueba_paquete)
        
        se_paquete <- sqrt(
            V_paquete["z", "z"]
        )
        
        validacion_paquete <- (
            abs(se_paquete - reducido$se_cr2) < 1e-7
        )
        
        cat("Error estandar concordante:",
            validacion_paquete, "\n")
        
        stopifnot(validacion_paquete)
        
    } else {
        
        cat("\nclubSandwich no esta disponible.\n")
        cat("Se conserva la validacion matricial directa.\n")
        cat("No se instalaran paquetes automaticamente.\n")
        
    }
    
    rm(
        X, Xw, H, M, L, B,
        C_directo, prueba, modelo_prueba
    )
    
    gc()
    
    # ===================================================
    # 8. CARGAR BASE ECONOMETRICA
    # ===================================================
    
    cat("\n===== CARGANDO BASE DEFINITIVA =====\n")
    
    base <- readRDS(archivo)
    
    variables <- c(
        "calidad_empleo",
        "indice_turistico",
        "edad",
        "mujer",
        "urbano",
        "educacion_factor",
        "fexp",
        "clave_provincia"
    )
    
    stopifnot(all(variables %in% names(base)))
    
    base <- as.data.frame(
        base[, variables]
    )
    
    stopifnot(
        nrow(base) == 161906,
        all(complete.cases(base)),
        length(unique(base$clave_provincia)) == 24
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
    
    for (v in c(
        "calidad_empleo",
        "indice_turistico",
        "edad",
        "mujer",
        "urbano",
        "fexp"
    )) {
        
        base[[v]] <- numero(base[[v]])
        
    }
    
    stopifnot(
        all(base$calidad_empleo %in% 0:1),
        all(base$mujer %in% 0:1),
        all(base$urbano %in% 0:1),
        all(is.finite(base$fexp) & base$fexp > 0)
    )
    
    # Normalizacion numerica de pesos.
    # No altera la estimacion puntual del logit.
    
    base$peso <- base$fexp / mean(base$fexp)
    
    cat("Observaciones:", nrow(base), "\n")
    
    cat("Provincias:",
        length(unique(base$clave_provincia)), "\n")
    
    cat("\nCategorias educativas:\n")
    
    print(levels(factor(base$educacion_factor)))
    
    # ===================================================
    # 9. REESTIMAR UNICAMENTE EL MODELO PRINCIPAL
    # ===================================================
    
    cat("\n===== MODELO LOGIT PRINCIPAL =====\n")
    
    modelo <- glm(
        calidad_empleo ~
            indice_turistico +
            edad +
            I(edad^2) +
            mujer +
            urbano +
            educacion_factor,
        
        data = base,
        
        family = quasibinomial(link = "logit"),
        
        weights = peso,
        
        control = glm.control(
            epsilon = 1e-10,
            maxit = 50
        ),
        
        na.action = na.fail
    )
    
    print(coef(modelo))
    
    stopifnot(
        modelo$converged,
        nobs(modelo) == 161906
    )
    
    beta <- unname(
        coef(modelo)["indice_turistico"]
    )
    
    referencia_beta <- 0.28502347
    
    cat("\nCoeficiente reconstruido:", beta, "\n")
    
    cat("Coeficiente historico:",
        referencia_beta, "\n")
    
    stopifnot(
        abs(beta - referencia_beta) < 1e-6
    )
    
    # ===================================================
    # 10. CALCULAR CR2 EN LA MUESTRA COMPLETA
    # ===================================================
    
    cat("\n===== CALCULANDO CR2 PROVINCIAL =====\n")
    
    resultado <- cr2_reducido(
        modelo,
        base$clave_provincia,
        "indice_turistico"
    )
    
    referencia_se <- 0.08122588
    
    diferencia_hc1 <- abs(
        resultado$se_hc1 - referencia_se
    )
    
    diferencia_hc1_completo <- abs(
        resultado$se_hc1_completo - referencia_se
    )
    
    hc1_coincide <- min(
        diferencia_hc1,
        diferencia_hc1_completo
    ) < 1e-6
    
    cat("\n===== CONTRASTE HC1 =====\n")
    
    cat("HC1 provincial:", resultado$se_hc1, "\n")
    
    cat("HC1 con ajuste adicional:",
        resultado$se_hc1_completo, "\n")
    
    cat("HC1 historico:", referencia_se, "\n")
    
    cat("Concordancia:", hc1_coincide, "\n")
    
    # ===================================================
    # 11. RESULTADOS CR2
    # ===================================================
    
    resumen <- data.frame(
        metodo = "CR2 - Satterthwaite",
        
        observaciones = resultado$n,
        
        provincias = resultado$G,
        
        parametros = resultado$k,
        
        coeficiente = resultado$coeficiente,
        
        error_estandar = resultado$se_cr2,
        
        grados_libertad = resultado$gl,
        
        p_valor = resultado$p,
        
        ic95_inferior = resultado$inferior,
        
        ic95_superior = resultado$superior,
        
        odds_ratio = exp(resultado$coeficiente),
        
        or_inferior = exp(resultado$inferior),
        
        or_superior = exp(resultado$superior)
    )
    
    cat("\n===== RESULTADO CR2 =====\n")
    
    print(resumen, row.names = FALSE)
    
    # ===================================================
    # 12. DIAGNOSTICO DE INFLUENCIA PROVINCIAL
    # ===================================================
    
    diagnostico <- resultado$diagnostico
    
    diagnostico <- diagnostico[
        order(
            diagnostico$leverage_maximo,
            decreasing = TRUE
        ),
    ]
    
    cat("\n===== DIAGNOSTICO PROVINCIAL =====\n")
    
    print(diagnostico, row.names = FALSE)
    
    # ===================================================
    # 13. CONTROLES
    # ===================================================
    
    intactos <- identical(
        md5_original,
        tools::md5sum(protegidos)
    )
    
    controles <- data.frame(
        control = c(
            "Validacion matricial directa",
            "161906 observaciones conservadas",
            "24 conglomerados provinciales",
            "Modelo convergente",
            "Coeficiente historico concordante",
            "Error estandar HC1 concordante",
            "Error estandar CR2 finito y positivo",
            "Grados de libertad CR2 validos",
            "Intervalo CR2 valido",
            "Archivos protegidos intactos"
        ),
        
        correcto = c(
            all(prueba_numerica$coincide),
            
            resultado$n == 161906,
            
            resultado$G == 24,
            
            modelo$converged,
            
            abs(beta - referencia_beta) < 1e-6,
            
            hc1_coincide,
            
            is.finite(resultado$se_cr2) &&
                resultado$se_cr2 > 0,
            
            is.finite(resultado$gl) &&
                resultado$gl > 0,
            
            resultado$inferior < beta &&
                resultado$superior > beta,
            
            intactos
        )
    )
    
    # ===================================================
    # 14. GUARDAR RESULTADOS ADICIONALES
    # ===================================================
    
    write.csv(
        resumen,
        file.path(carpeta, "resultado_cr2_38b.csv"),
        row.names = FALSE
    )
    
    write.csv(
        diagnostico,
        file.path(carpeta, "diagnostico_provincial_38b.csv"),
        row.names = FALSE
    )
    
    write.csv(
        resultado$vcov,
        file.path(carpeta, "matriz_cr2_38b.csv")
    )
    
    write.csv(
        controles,
        file.path(carpeta, "controles_38b.csv"),
        row.names = FALSE
    )
    
    write.csv(
        data.frame(
            clubSandwich_disponible = paquete_disponible,
            error_estandar_concordante = validacion_paquete
        ),
        file.path(carpeta, "contraste_clubSandwich_38b.csv"),
        row.names = FALSE
    )
    
    # ===================================================
    # 15. RESUMEN FINAL
    # ===================================================
    
    cat("\n===== CONTROLES DEFINITIVOS =====\n")
    
    print(controles, row.names = FALSE)
    
    cat("\nControles correctos:",
        sum(controles$correcto),
        "de", nrow(controles), "\n")
    
    cat("Coeficiente CR2:",
        resultado$coeficiente, "\n")
    
    cat("Error estandar CR2:",
        resultado$se_cr2, "\n")
    
    cat("Grados de libertad:",
        resultado$gl, "\n")
    
    cat("Valor p CR2:",
        resultado$p, "\n")
    
    cat("Intervalo inferior:",
        resultado$inferior, "\n")
    
    cat("Intervalo superior:",
        resultado$superior, "\n")
    
    cat("Archivos protegidos intactos:",
        intactos, "\n")
    
    cat("\n====================================\n")
    
    if (all(controles$correcto)) {
        
        cat("CALCULO CR2 38B COMPLETADO\n")
        
    } else {
        
        cat("RESULTADO CR2 REQUIERE REVISION\n")
        
    }
    
    cat("====================================\n")
    
    cat("No se modificaron las bases.\n")
    cat("No se modifico renv.lock.\n")
    cat("No se reemplazaron las tablas finales.\n")
    
}

auditar_38b()
