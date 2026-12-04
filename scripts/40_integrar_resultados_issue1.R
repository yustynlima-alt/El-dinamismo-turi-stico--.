# 40B: integrar evidencia CR2 validada sin reestimar modelos.
# Ejecutar desde la raiz despues de 12 y 38C/39; usa evidencia de la misma base.
local({
  stopifnot(file.exists('_quarto.yml'), requireNamespace('ggplot2', quietly=TRUE))
  A <- 'resultados/auditoria'; F <- 'resultados/tablas/finales'; G <- 'resultados/graficos/finales'
  leer <- function(p) {
    stopifnot(file.exists(p), file.info(p)$size>0)
    read.csv(p, stringsAsFactors=FALSE, check.names=FALSE, na.strings=c('', 'NA'))
  }
  check <- function(n, cantidad, col='correcto') {
    t <- leer(file.path(A,n)); stopifnot(nrow(t)==cantidad, col %in% names(t), isTRUE(all(t[[col]])))
  }
  check('controles_integrales_39.csv',15)
  check('controles_38c.csv',15)
  check('controles_38b.csv',10)
  check('controles_externos_cr2_38b2.csv',5)
  check('contraste_completo_inec_34b.csv',48,'coincide')
  cols <- c('inferencia','coeficiente','error_estandar','gl','p_valor','limite_inferior','limite_superior')
  metodos <- c('Taylor_ENEMDU','HC1_provincia','CV3J provincial','CR2 linealizado - Satterthwaite')
  inf <- leer(file.path(A,'inferencia_definitiva_39.csv'))
  ev <- leer(file.path(A,'resultado_cr2_38b.csv'))
  old <- leer(file.path(F,'T10_inferencia_modelo_principal.csv'))
  estado <- leer(file.path(F,'T11_estado_CR2.csv'))
  res <- leer(file.path(F,'resumen_resultados.csv'))
  rob <- leer(file.path(F,'T08_robustez.csv'))
  principal <- rob[rob$escenario=='Principal: 24 provincias',,drop=FALSE]
  stopifnot(nrow(inf)==4L,setequal(inf$inferencia,metodos),!anyDuplicated(inf$inferencia),
            all(cols %in% names(inf)), nrow(ev)==1L, ev$observaciones==161906,ev$provincias==24,ev$parametros==10,
            nrow(old) %in% 3:4, !anyDuplicated(old$inferencia), all(cols %in% names(old)),
            nrow(estado)==1L,nrow(res)==1L,nrow(principal)==1L)
  inf <- inf[match(metodos,inf$inferencia),cols,drop=FALSE]
  rownames(inf) <- NULL
  num <- cols[-1]
  igual <- function(x,y,tol=1e-8) isTRUE(all.equal(unname(as.numeric(x)),unname(as.numeric(y)),tolerance=tol,check.attributes=FALSE))
  stopifnot(all(is.finite(as.matrix(inf[,num]))),all(inf$error_estandar>0),all(inf$gl>0),
            all(metodos[1:3] %in% old$inferencia),all(old$inferencia %in% metodos))
  for (v in num) stopifnot(igual(old[[v]],inf[[v]][match(old$inferencia,inf$inferencia)]))
  cr <- inf[4,,drop=FALSE]
  stopifnot(igual(cr$coeficiente,ev$coeficiente),igual(cr$error_estandar,ev$error_estandar),
            igual(cr$gl,ev$grados_libertad),igual(cr$p_valor,ev$p_valor),
            igual(cr$limite_inferior,ev$ic95_inferior),igual(cr$limite_superior,ev$ic95_superior),
            igual(res$coef_principal,cr$coeficiente),igual(res$p_HC1,principal$p_valor),
            abs(principal$p_valor - 2*pt(-abs(principal$coeficiente/principal$error_estandar),df=principal$gl)) < 1e-10,
            abs(res$p_HC1-inf$p_valor[2]) < 1e-8,
            abs(res$p_HC1-inf$p_valor[2])/abs(inf$p_valor[2]) < 1e-6,
            abs(principal$error_estandar-inf$error_estandar[2]) < 1e-8,
            igual(res$p_jackknife,inf$p_valor[3]),res$observaciones==161906,res$provincias==24,
            igual(principal$coeficiente,cr$coeficiente),igual(principal$error_estandar,inf$error_estandar[2],1e-6),
            igual(inf$p_valor,2*pt(-abs(inf$coeficiente/inf$error_estandar),df=inf$gl)),
            igual(inf$limite_inferior,inf$coeficiente-qt(.975,inf$gl)*inf$error_estandar),
            igual(inf$limite_superior,inf$coeficiente+qt(.975,inf$gl)*inf$error_estandar),
            identical(inf$p_valor<.05,c(TRUE,TRUE,FALSE,FALSE)))
  # Las tablas de resultados previas no se recalculan. Se modifica solo su capa de presentacion.
  estado$estado <- 'Calculado (linealizado)'
  for (v in num) estado[[v]] <- cr[[v]]
  estado$efecto_marginal_pp <- NA_real_
  estado$observaciones <- ev$observaciones; estado$provincias <- ev$provincias
  estado$detalle <- 'CR2 sobre el modelo de trabajo linealizado; gl Satterthwaite. No equivale al CR2 directo del GLM. AME CR2 no calculado.'
  res$estado_CR2 <- estado$estado
  res$p_CR2_linealizado <- cr$p_valor
  res$se_CR2_linealizado <- cr$error_estandar
  res$gl_CR2_linealizado <- cr$gl
  # Preparar todas las salidas antes de reemplazarlas.
  tmp <- tempfile('issue1_40b_'); dir.create(tmp)
  destinos <- c(file.path(F,c('T10_inferencia_modelo_principal.csv','T11_estado_CR2.csv','resumen_resultados.csv')),
               file.path(G,'inferencia_modelo_principal.png'))
  nuevos <- file.path(tmp,basename(destinos))
  write.csv(inf,nuevos[1],row.names=FALSE,na='')
  write.csv(estado,nuevos[2],row.names=FALSE,na='')
  write.csv(res,nuevos[3],row.names=FALSE,na='')
  # Se mantienen los 10 graficos finales y se sustituye solo el de inferencia.
  z <- inf
  etiquetas <- c('Taylor ENEMDU','HC1 provincial','Jackknife provincial','CR2 linealizado')
  z$metodo <- factor(z$inferencia,levels=rev(metodos[c(1,2,4,3)]),labels=rev(etiquetas[c(1,2,4,3)]))
  p <- ggplot2::ggplot(z,ggplot2::aes(x=coeficiente,y=metodo))+
    ggplot2::geom_vline(xintercept=0,linetype='dashed',colour='grey50')+
    ggplot2::geom_segment(ggplot2::aes(x=limite_inferior,xend=limite_superior,yend=metodo),linewidth=.9,colour='#52758A')+
    ggplot2::geom_point(size=3,colour='#034E7B')+
    ggplot2::labs(title='Inferencia del modelo Logit ajustado',subtitle='Mismo coeficiente; intervalos de confianza al 95%',
      x='Coeficiente del índice turístico',y=NULL,caption='CR2 linealizado: coeficiente, no AME. Métodos separados; ENEMDU 2025.')+
    ggplot2::theme_minimal(base_size=12)+ggplot2::theme(plot.title=ggplot2::element_text(face='bold'),panel.grid.minor=ggplot2::element_blank(),plot.caption=ggplot2::element_text(hjust=0,size=9))
  ggplot2::ggsave(nuevos[4],p,width=9,height=4.5,dpi=300,bg='white')
  # Actualizar el libro agregado para que no contenga la tabla antigua.
  libro <- file.path(F,'tablas_finales.xlsx')
  if(file.exists(libro) || requireNamespace('writexl',quietly=TRUE)) {
    stopifnot(requireNamespace('writexl',quietly=TRUE))
    tablas <- sort(list.files(F,pattern='^T[0-9]{2}_.*\\.csv$',full.names=TRUE))
    stopifnot(length(tablas)==12L)
    datos <- setNames(lapply(tablas,leer),tools::file_path_sans_ext(basename(tablas)))
    datos$T10_inferencia_modelo_principal <- inf; datos$T11_estado_CR2 <- estado
    nuevo_libro <- file.path(tmp,basename(libro))
    writexl::write_xlsx(datos,nuevo_libro)
    destinos <- c(destinos,libro); nuevos <- c(nuevos,nuevo_libro)
  }
  notas <- file.path('documentacion','notas_resultados_finales.md')
  nuevo_notas <- file.path(tmp,basename(notas))
  texto <- readLines(notas,encoding='UTF-8',warn=FALSE)
  # Conservar las notas historicas, actualizar solamente la inferencia y sus pendientes.
  texto <- sub('^Se distinguen errores Taylor ENEMDU, HC1 provincial y jackknife provincial[.]$','Se distinguen Taylor ENEMDU, HC1 provincial, CR2 linealizado y jackknife provincial.',texto)
  texto <- texto[!grepl('^CR2:',texto)]
  texto <- texto[!grepl('^Quedan pendientes verificacion documental de fuentes|^Concordancia poblacional verificada 48/48',texto)]
  texto <- c(texto,sprintf('CR2: linealizado, EE %.6f, gl %.6f, p %.6f. Para el coeficiente; AME CR2 no calculado.',cr$error_estandar,cr$gl,cr$p_valor),
             'Concordancia poblacional verificada 48/48; queda pendiente la fecha efectiva del catastro, lectura integral, permisos y reproduccion ampliada.')
  writeLines(enc2utf8(texto),nuevo_notas,useBytes=TRUE)
  destinos <- c(destinos,notas); nuevos <- c(nuevos,nuevo_notas)
  stopifnot(all(file.exists(nuevos)),all(file.info(nuevos)$size>0))
  # Verificar el CSV preparado antes de copiarlo.
  ver <- leer(nuevos[1]); stopifnot(nrow(ver)==4L,identical(ver$inferencia,metodos))
  for (v in num) stopifnot(igual(ver[[v]],inf[[v]]))
  # Respaldo con huellas. En caso de fallo de copia, restaurar todos los destinos previos.
  respaldo <- tempfile('antes_40B_tablas_',tmpdir='respaldo'); dir.create(respaldo,recursive=TRUE)
  existentes <- file.exists(destinos); huellas <- tools::md5sum(destinos[existentes])
  for(p in destinos[existentes]) {
    q <- file.path(respaldo,p); dir.create(dirname(q),recursive=TRUE,showWarnings=FALSE)
    stopifnot(file.copy(p,q,overwrite=FALSE))
  }
  stopifnot(identical(unname(huellas),unname(tools::md5sum(file.path(respaldo,destinos[existentes])))))
  ok <- tryCatch({
    stopifnot(all(file.copy(nuevos,destinos,overwrite=TRUE)))
    stopifnot(identical(unname(tools::md5sum(nuevos)),unname(tools::md5sum(destinos))))
    TRUE
  },error=function(e) {message(conditionMessage(e)); FALSE})
  if(!ok) {
    restaurado <- all(file.copy(file.path(respaldo,destinos[existentes]),destinos[existentes],overwrite=TRUE))
    unlink(destinos[!existentes]); stop('Copia fallida; restauracion: ',restaurado,'. Respaldo: ',respaldo)
  }
  write.csv(data.frame(archivo=destinos,md5=unname(tools::md5sum(destinos)),bytes=file.info(destinos)$size),file.path(A,'salidas_40b.csv'),row.names=FALSE)
  print(inf,row.names=FALSE,digits=8)
  cat('\n40B TABLAS Y GRAFICO INTEGRADOS. Respaldo: ',respaldo,'\n',sep='')
  cat('CR2 linealizado para el coeficiente; no se ejecutaron regresiones.\n')
})
