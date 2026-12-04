# Conversion de codigos CONDACT: preserva los valores SPSS, no sus etiquetas.
codigo_condact_99d <- function (x) 
{
    if (is.factor(x)) 
        x <- as.character(x)
    if (inherits(x, "vctrs_vctr")) 
        x <- vctrs::vec_data(x)
    stopifnot(is.numeric(x) || is.character(x))
    z <- suppressWarnings(as.numeric(trimws(as.character(x))))
    stopifnot(all(is.na(x) | !is.na(z)))
    z
}

# ============================================================
# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# Turismo y calidad del empleo en Ecuador
# SCRIPT 11: ROBUSTEZ E INFLUENCIA PROVINCIAL - CORREGIDO
# Ejecutar desde la raiz del proyecto. No instala paquetes.
# ============================================================

library(dplyr)
library(ggplot2)
stopifnot(file.exists('_quarto.yml'))
for (p in c('resultados/tablas','resultados/graficos','resultados/auditoria',
            'documentacion')) dir.create(p, recursive = TRUE, showWarnings = FALSE)

# 1. Base y resultados previos. No modificar archivos originales.
ruta <- 'datos/procesados/base_modelos_ocupados.rds'
ruta10 <- 'resultados/tablas/resultados_turismo_10.csv'
stopifnot(file.exists(ruta), file.exists(ruta10))
indices <- c('indice_turistico','indice_2025','indice_ruc_codigo',
             'indice_total','indice_alojamiento','indice_alojamiento_id',
             'indice_oferta_absoluta')
controles <- c('edad','edad_cuadrado','mujer','urbano','educacion_factor')
vars <- c('calidad_empleo','clave_provincia','fexp','condact',
          setdiff(controles,'edad_cuadrado'),indices)
base <- readRDS(ruta)
stopifnot(all(vars %in% names(base)), nrow(base) == 161906)
base <- as.data.frame(base[vars])
base$edad_cuadrado <- base$edad^2
stopifnot(!anyNA(base), all(is.finite(base$fexp)), all(base$fexp > 0),
          all(base$calidad_empleo %in% 0:1),
          all(vapply(base[indices], function(x) all(is.finite(x)), logical(1))))
base$educacion_factor <- relevel(factor(base$educacion_factor), ref='Educacion basica')
base$peso <- as.numeric(base$fexp)/mean(base$fexp)
base$clasificado <- codigo_condact_99d(base$condact) %in% 1:5
stopifnot(sum(base$clasificado) == 161456,
          abs(weighted.mean(base$calidad_empleo,base$peso)*100-38.50451)<1e-5)
provincias <- sort(unique(base$clave_provincia))
stopifnot(length(provincias)==24, 'galapagos' %in% provincias)
rev <- base |> group_by(clave_provincia) |>
  summarise(across(all_of(indices), n_distinct), .groups='drop')
stopifnot(all(as.matrix(rev[indices])==1))

# 2. Compactar perfiles identicos. El logit ponderado conserva exactamente
# la funcion objetivo, el score por provincia y la matriz de informacion.
# No se compacta ni redefine el diseno ENEMDU: esta etapa usa inferencia
# provincial por separado. n conserva el numero ORIGINAL de observaciones.
claves <- c('clave_provincia', controles, indices, 'clasificado')
celdas <- base |> group_by(across(all_of(claves))) |>
  summarise(n=n(),
            peso_total=sum(peso),
            suma_pesos2=sum(peso^2),
            casos_ponderados=sum(peso*calidad_empleo), .groups='drop') |>
  rename(peso=peso_total, peso2=suma_pesos2, casos=casos_ponderados) |>
  mutate(calidad_empleo=casos/peso)
# Validar los totales originales y la respuesta de cada perfil.
stopifnot(sum(celdas$n)==nrow(base),
          isTRUE(all.equal(sum(celdas$peso),sum(base$peso),tolerance=1e-10)),
          isTRUE(all.equal(sum(celdas$peso2),sum(base$peso^2),tolerance=1e-10)),
          isTRUE(all.equal(sum(celdas$casos),sum(base$peso*base$calidad_empleo),tolerance=1e-10)),
          all(is.finite(celdas$calidad_empleo)),
          all(celdas$calidad_empleo>=0 & celdas$calidad_empleo<=1),
          abs(sum(celdas$casos)/sum(celdas$peso)-
              weighted.mean(base$calidad_empleo,base$peso))<1e-10)
cat('Compactacion validada: pesos, pesos cuadrados y casos coinciden.\n')
cat('Observaciones originales:', nrow(base), '\nPerfiles compactados:',nrow(celdas),'\n')
write.csv(data.frame(observaciones=nrow(base),perfiles=nrow(celdas)),
          'resultados/auditoria/compactacion_11.csv',row.names=FALSE)
rm(base); invisible(gc())

# 3. Logit ajustado y covarianza HC1 provincial.
# Usar N individual, no numero de perfiles, en la correccion de HC1.
f <- calidad_empleo ~ indice_prueba + edad + edad_cuadrado + mujer + urbano + educacion_factor
ajustar <- function(datos, indicador, nombre) {
  d <- as.data.frame(datos)
  d$indice_prueba <- d[[indicador]]
  m <- glm(f, data=d, weights=peso, family=quasibinomial('logit'),
           na.action=na.fail, control=glm.control(maxit=50,epsilon=1e-10))
  b <- coef(m)
  stopifnot(isTRUE(m$converged), all(is.finite(b)), m$rank==length(b))
  X <- model.matrix(m)
  p <- as.numeric(fitted(m)); w <- d$peso
  D <- p*(1-p); j <- match('indice_prueba',names(b))
  N <- sum(d$n); G <- length(unique(d$clave_provincia)); k <- length(b)
  H <- crossprod(X, X*as.vector(w*D))
  Hinv <- chol2inv(chol(H))
  S <- rowsum(X*as.vector(w*(d$calidad_empleo-p)), d$clave_provincia)
  V <- Hinv %*% crossprod(S) %*% Hinv * (G/(G-1))*((N-1)/(N-k))
  dimnames(V) <- list(names(b),names(b))
  se <- sqrt(V[j,j]); gl <- G-1; crit <- qt(.975,gl)
  a <- w/sum(w)
  ame <- b[j]*sum(a*D)
  grad <- b[j]*as.numeric(crossprod(X,a*D*(1-2*p)))
  grad[j] <- grad[j]+sum(a*D)
  se_ame <- sqrt(as.numeric(crossprod(grad,V %*% grad)))
  stopifnot(is.finite(se),se>0,is.finite(se_ame),se_ame>0)
  data.frame(escenario=nombre,indicador=indicador,observaciones=N,provincias=G,
             coeficiente=unname(b[j]),error_estandar=se,gl=gl,
             p_valor=unname(2*pt(-abs(b[j]/se),gl)),
             limite_inferior=unname(b[j]-crit*se),limite_superior=unname(b[j]+crit*se),
             odds_ratio=unname(exp(b[j])),
             efecto_marginal_pp=unname(ame)*100,error_marginal_pp=se_ame*100,
             marginal_inferior_pp=unname(ame-crit*se_ame)*100,
             marginal_superior_pp=unname(ame+crit*se_ame)*100,
             p_marginal=unname(2*pt(-abs(ame/se_ame),gl)),row.names=NULL)
}

# 4. Reproducir M2 antes de interpretar escenarios nuevos.
principal <- ajustar(celdas,'indice_turistico','Principal: 24 provincias')
ref <- read.csv(ruta10,stringsAsFactors=FALSE) |>
  filter(modelo=='M2',inferencia=='HC1_provincia')
stopifnot(nrow(ref)==1, abs(principal$coeficiente-ref$coeficiente)<1e-5,
          abs(principal$error_estandar-ref$error_estandar)<1e-5)
cat('\n===== REPRODUCCION DEL MODELO PRINCIPAL =====\n')
print(principal,row.names=FALSE)

# 5. Sensibilidad de la medida turistica. Misma muestra y controles.
labels <- c('Poblacion 2025','RUC + codigo ratificado','Todos los estados de registro',
            'Alojamiento ratificado','Alojamiento por RUC + codigo','Oferta absoluta')
alternativas <- bind_rows(lapply(seq_along(labels),function(i) {
  cat('Estimando:',labels[i],'\n')
  ajustar(celdas,indices[i+1],labels[i])
}))

# 6. Sensibilidad de la definicion laboral y exclusion de Galapagos.
# Se conserva la escala original de los indices de las 24 provincias.
clasificados <- ajustar(filter(celdas,clasificado),'indice_turistico',
                       'Solo empleo clasificado')
stopifnot(clasificados$observaciones==161456)
cat('\n===== EXCLUSION DE CADA PROVINCIA =====\n')
loo <- bind_rows(lapply(provincias,function(prov) {
  cat('Excluyendo:',prov,'\n')
  r <- ajustar(filter(celdas,clave_provincia!=prov),'indice_turistico',
              paste('Sin',prov))
  r$provincia_excluida <- prov
  r$diferencia_coef <- r$coeficiente-principal$coeficiente
  r
}))
stopifnot(nrow(loo)==24,all(loo$provincias==23))
sin_galapagos <- loo |> filter(provincia_excluida=='galapagos') |>
  select(all_of(names(principal)))
robustez <- bind_rows(principal,alternativas,clasificados,sin_galapagos)
write.csv(robustez,'resultados/tablas/robustez_modelos_11.csv',row.names=FALSE)
write.csv(loo,'resultados/tablas/influencia_provincial_11.csv',row.names=FALSE)

# 7. Jackknife provincial CV3J para el coeficiente principal.
# Reutiliza las 24 estimaciones sin una provincia. t(G-1) aproximada.
# Ref.: MacKinnon, Nielsen y Webb (2025), DOI 10.1080/07474938.2025.2515161.
G <- nrow(loo); bj <- loo$coeficiente; b <- principal$coeficiente
se_j <- sqrt((G-1)/G*sum((bj-mean(bj))^2))
stopifnot(is.finite(se_j),se_j>0)
crit <- qt(.975,G-1)
jackknife <- data.frame(modelo='M2 Logit ajustado',inferencia='CV3J provincial',
                       coeficiente=b,error_estandar=se_j,gl=G-1,
                       p_valor=2*pt(-abs(b/se_j),G-1),
                       limite_inferior=b-crit*se_j,limite_superior=b+crit*se_j,
                       observaciones=principal$observaciones,provincias=G)
write.csv(jackknife,'resultados/tablas/jackknife_provincial_11.csv',row.names=FALSE)

# 8. CR2-Satterthwaite del modelo lineal, en perfiles compactados.
# Los pesos son de encuesta, no de precision. El target diagonal se deriva
# de un modelo de trabajo de errores individuales homocedasticos independientes:
# Var(media ponderada de una celda) proporcional a sum(w_i^2)/sum(w_i)^2.
# El ajuste se calcula sobre las celdas; es una sensibilidad territorial,
# no la varianza Taylor ni un reemplazo del diseno de encuesta.
# Limite prudente para evitar matrices densas excesivas en computadoras lentas.
# Cambiar ejecutar_cr2 a FALSE si hay limitaciones de memoria.
ejecutar_cr2 <- TRUE
cr2 <- tryCatch({
  if (!ejecutar_cr2) stop('CR2 desactivado por configuracion.')
  if (!requireNamespace('clubSandwich',quietly=TRUE)) stop('clubSandwich no disponible.')
  d <- celdas |> group_by(across(all_of(c('clave_provincia',controles,'indice_turistico')))) |>
    summarise(n_total=sum(n),peso_total=sum(peso),suma_pesos2=sum(peso2),
              casos_ponderados=sum(casos),.groups='drop') |>
    rename(n=n_total,peso=peso_total,peso2=suma_pesos2,casos=casos_ponderados) |>
    mutate(calidad_empleo=casos/peso,indice_prueba=indice_turistico) |>
    as.data.frame()
  tamanos <- as.numeric(table(d$clave_provincia))
  if (max(tamanos)>1600 || sum(tamanos^2)>12000000) {
    stop('CR2 omitido para proteger memoria; CV3J permanece disponible.')
  }
  l <- lm(f,data=d,weights=peso,na.action=na.fail)
  j <- match('indice_prueba',names(coef(l)))
  ref4 <- read.csv(ruta10,stringsAsFactors=FALSE) |>
    filter(modelo=='M4',inferencia=='HC1_provincia')
  stopifnot(nrow(ref4)==1,abs(coef(l)[j]-ref4$coeficiente)<1e-5)
  V2 <- clubSandwich::vcovCR(l,cluster=d$clave_provincia,type='CR2',
                            target=d$peso2/d$peso^2,inverse_var=FALSE)
  z <- as.data.frame(clubSandwich::coef_test(l,vcov=V2,test='Satterthwaite'))
  stopifnot(all(c('df_Satt','p_Satt') %in% names(z)))
  gl <- z$df_Satt[j]; p <- z$p_Satt[j]; se <- sqrt(V2[j,j]); b <- unname(coef(l)[j])
  stopifnot(is.finite(gl),gl>0,is.finite(se),se>0,is.finite(p))
  data.frame(estado='Calculado',coeficiente=b,error_estandar=se,gl=gl,p_valor=p,
             limite_inferior=b-qt(.975,gl)*se,limite_superior=b+qt(.975,gl)*se,
             efecto_marginal_pp=b*100,observaciones=sum(d$n),provincias=length(tamanos),
             detalle='CR2 en perfiles; target de trabajo homocedastico individual')
},error=function(e) {
  data.frame(estado='Pendiente',coeficiente=NA_real_,error_estandar=NA_real_,gl=NA_real_,
             p_valor=NA_real_,limite_inferior=NA_real_,limite_superior=NA_real_,
             efecto_marginal_pp=NA_real_,observaciones=principal$observaciones,
             provincias=24,detalle=conditionMessage(e))
})
write.csv(cr2,'resultados/tablas/lineal_cr2_11.csv',row.names=FALSE)

# 9. Resumen e indicadores de influencia. No seleccionar por significancia.
resumen <- data.frame(coef_principal=principal$coeficiente,
                      coef_sin_galapagos=sin_galapagos$coeficiente,
                      marginal_principal_pp=principal$efecto_marginal_pp,
                      marginal_sin_galapagos_pp=sin_galapagos$efecto_marginal_pp,
                      coef_min_loo=min(loo$coeficiente),coef_max_loo=max(loo$coeficiente),
                      exclusiones_con_signo_positivo=sum(loo$coeficiente>0),
                      exclusiones_p_menor_005=sum(loo$p_valor<.05),
                      provincia_mayor_influencia=loo$provincia_excluida[which.max(abs(loo$diferencia_coef))],
                      p_jackknife=jackknife$p_valor,estado_cr2=cr2$estado)
write.csv(resumen,'resultados/auditoria/resumen_robustez_11.csv',row.names=FALSE)

# 10. Graficos comparables. Intervalos HC1 y AME delta condicionales.
plot_rob <- ggplot(robustez,aes(x=efecto_marginal_pp,y=reorder(escenario,efecto_marginal_pp)))+
  geom_vline(xintercept=0,linetype='dashed',color='grey50')+
  geom_segment(aes(x=marginal_inferior_pp,xend=marginal_superior_pp,
                   yend=reorder(escenario,efecto_marginal_pp)),color='#52758A')+
  geom_point(size=2.8,color='#034E7B')+
  labs(title='Robustez del Logit ajustado',subtitle='IC 95% HC1 provincial',
       x='Derivada promedio ponderada (puntos porcentuales)',y=NULL,
       caption='Cada indicador alternativo tiene su propia escala estandarizada. No causal.')+
  theme_minimal(base_size=11)
ggsave('resultados/graficos/robustez_modelos_11.png',plot_rob,width=10,height=6,dpi=300,bg='white')
plot_loo <- ggplot(loo,aes(x=coeficiente,y=reorder(provincia_excluida,coeficiente)))+
  geom_vline(xintercept=0,linetype='dashed',color='grey50')+
  geom_vline(xintercept=principal$coeficiente,linetype='dotted',color='#D97706')+
  geom_segment(aes(x=limite_inferior,xend=limite_superior,
                   yend=reorder(provincia_excluida,coeficiente)),color='#52758A')+
  geom_point(aes(color=provincia_excluida=='galapagos'),size=2.6)+
  scale_color_manual(values=c('FALSE'='#034E7B','TRUE'='#D97706'),guide='none')+
  labs(title='Influencia de cada provincia',subtitle='Logit ajustado excluyendo una provincia a la vez',
       x='Coeficiente del indice e IC 95% HC1',y='Provincia excluida',
       caption='Linea punteada: coeficiente de las 24 provincias. Escala del indice fija.')+
  theme_minimal(base_size=11)
ggsave('resultados/graficos/influencia_provincial_11.png',plot_loo,width=10,height=8,dpi=300,bg='white')

# 11. Documentar decisiones y conservar resultados agregados.
writeLines(c('# Robustez e influencia provincial','',
  'Modelo principal: Logit ajustado, misma especificacion del script 10.',
  'Se prueban seis mediciones alternativas, empleo clasificado y 24 exclusiones provinciales.',
  'La escala de los indices no se recalcula al excluir provincias.',
  'Los perfiles identicos se compactan conservando pesos, casos y N individual.',
  'La equivalencia del coeficiente y EE HC1 principal se contrasta con el script 10.',
  'Los intervalos HC1 usan t con G-1 grados de libertad; son aproximados.',
  'Los AME son derivadas locales ponderadas; IC delta condicionales a las covariables.',
  'Los AME de submuestras se promedian sobre sus propios ocupados; cambia la poblacion objetivo.',
  'Jackknife CV3J provincial para el coeficiente del Logit principal, centrado en la media de exclusiones.',
  'Referencia: MacKinnon, Nielsen y Webb (2025), https://doi.org/10.1080/07474938.2025.2515161.',
  paste('CR2-Satterthwaite en modelo lineal compactado:',cr2$estado,cr2$detalle),
  'Los ajustes territoriales no integran simultaneamente el diseno complejo ENEMDU.',
  'No se excluyen provincias del modelo principal ni se selecciona una medida por significancia.',
  'Los resultados siguen siendo asociaciones, sin identificacion causal.'),
  'documentacion/pruebas_robustez.md')
capture.output(sessionInfo(),file='resultados/auditoria/sessionInfo_11.txt')
salidas <- c(file.path('resultados/tablas',c('robustez_modelos_11.csv','influencia_provincial_11.csv',
  'jackknife_provincial_11.csv','lineal_cr2_11.csv')),
  file.path('resultados/graficos',c('robustez_modelos_11.png','influencia_provincial_11.png')),
  'resultados/auditoria/resumen_robustez_11.csv','resultados/auditoria/compactacion_11.csv',
  'resultados/auditoria/sessionInfo_11.txt','documentacion/pruebas_robustez.md')
stopifnot(all(file.exists(salidas)),all(file.info(salidas)$size>0))
cat('\n===== RESULTADOS DE ROBUSTEZ =====\n')
print(as.data.frame(robustez |> select(escenario,observaciones,provincias,coeficiente,p_valor,
                                      efecto_marginal_pp,marginal_inferior_pp,marginal_superior_pp)),row.names=FALSE)
cat('\n===== INFLUENCIA DE LAS 24 PROVINCIAS =====\n')
print(as.data.frame(loo |> select(provincia_excluida,coeficiente,p_valor,efecto_marginal_pp)),row.names=FALSE)
cat('\n===== JACKKNIFE PROVINCIAL =====\n'); print(jackknife,row.names=FALSE)
cat('\n===== LINEAL CR2 =====\n'); print(cr2,row.names=FALSE)
cat('\n===== RESUMEN =====\n'); print(resumen,row.names=FALSE)
cat('\nSCRIPT 11 COMPLETADO CORRECTAMENTE\n')
cat('Estado CR2:',cr2$estado,'\n')
cat('TABLAS Y GRAFICOS GUARDADOS; BASES ORIGINALES SIN MODIFICACIONES\n')
