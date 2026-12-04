# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 15: AUDITORIA TECNICA Y CIENTIFICA (VERSION DE REVISION)
# Ejecutar desde la raiz. No instala paquetes ni reestima modelos.
# No modifica datos, capitulos, referencias ni documentos renderizados.
# Unica correccion: generador YAML del script 14, con respaldo si existe.
local({
stopifnot(file.exists('_quarto.yml'))
for (p in c('resultados/auditoria','documentacion','respaldo'))
  dir.create(p,recursive=TRUE,showWarnings=FALSE)
A <- 'resultados/auditoria'
F <- 'resultados/tablas/finales'
reg <- list()
anotar <- function(area,control,estado,detalle='') {
  reg[[length(reg)+1L]] <<- data.frame(area=area,control=control,
    estado=estado,detalle=as.character(detalle),stringsAsFactors=FALSE)
  invisible(NULL)
}
prueba <- function(area,control,expr,detalle='') {
  tryCatch({
    ok <- isTRUE(force(expr))
    anotar(area,control,if(ok) 'Correcto' else 'Revisar',detalle)
  },error=function(e) anotar(area,control,'Revisar',conditionMessage(e)))
}
existe <- function(p) length(p)>0L && all(file.exists(p)) &&
  all(!is.na(file.info(p)$size) & file.info(p)$size>0)
leer <- function(p) {
  stopifnot(existe(p)); read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
}
tab <- function(p) leer(file.path(F,p))
texto <- function(p) readLines(p,encoding='UTF-8',warn=FALSE)
igual <- function(x,y,tol=1e-7) length(x)==length(y) && length(x)>0 &&
  all(is.finite(x)) && all(is.finite(y)) && all(abs(x-y)<tol)
# 1. Corregir de forma persistente el origen del error YAML.
p14 <- 'scripts/14_integracion_quarto.R'
if(existe(p14)) {
  tryCatch({
    z <- texto(p14)
    marca <- "archivos[['_quarto.yml']] <- strsplit(yaml::as.yaml(config),"
    k <- grep(marca,z,fixed=TRUE)
    marca2 <- '# Booleanos YAML 1.2 para Quarto'
    if(any(grepl(marca2,z,fixed=TRUE))) {
      anotar('Reproduccion','Generador YAML 14','Correcto','Correccion ya presente')
    } else if(length(k)==1L) {
      nuevo <- append(z,c(marca2,
        "archivos[['_quarto.yml']] <- sub(': yes$', ': true', archivos[['_quarto.yml']])",
        "archivos[['_quarto.yml']] <- sub(': no$', ': false', archivos[['_quarto.yml']])"),after=k)
      respaldo <- file.path('respaldo',paste0('script14_antes_yaml_',format(Sys.time(),'%Y%m%d_%H%M%S'),'.R'))
      stopifnot(file.copy(p14,respaldo,overwrite=FALSE))
      tmp <- tempfile(fileext='.R')
      writeLines(enc2utf8(nuevo),tmp,useBytes=TRUE)
      invisible(parse(file=tmp,encoding='UTF-8'))
      stopifnot(file.copy(tmp,p14,overwrite=TRUE)); unlink(tmp)
      anotar('Reproduccion','Generador YAML 14','Correcto',paste('Respaldo:',respaldo))
    } else anotar('Reproduccion','Generador YAML 14','Revisar','No se encontro una linea unica para corregir; archivo intacto')
  },error=function(e) anotar('Reproduccion','Generador YAML 14','Revisar',conditionMessage(e)))
} else anotar('Reproduccion','Generador YAML 14','Pendiente','Guardar el script 14 como archivo .R en scripts; no basta ejecutarlo en consola')
# 2. Configuracion, capitulos y bibliografia.
qmd <- c('index.qmd',paste0('capitulos/',c('introduccion','marco_teorico',
  'metodologia','resultados','discusion','conclusiones'),'.qmd'),'references.qmd')
prueba('Quarto','Ocho archivos QMD',existe(qmd))
prueba('Quarto','Booleanos YAML 1.2',!any(grepl(': (yes|no)[[:space:]]*$',texto('_quarto.yml'))))
prueba('Quarto','Configuracion de libro',{
  y <- yaml::read_yaml('_quarto.yml')
  identical(y$project$type,'book') && identical(y$project[['output-dir']],'_book') &&
    identical(unlist(y$book$chapters,use.names=FALSE),qmd) &&
    all(c('html','docx') %in% names(y$format)) && identical(y$format$html$toc,TRUE) &&
    identical(y$format$docx$toc,TRUE) && identical(y$execute$echo,FALSE)
})
prueba('Bibliografia','56 claves unicas y todas citadas',{
  b <- texto('references.bib'); t <- unlist(lapply(qmd,texto),use.names=FALSE)
  claves <- sub('^@[[:alpha:]]+\\{([^,]+),.*$','\\1',grep('^@[[:alpha:]]+\\{',b,value=TRUE))
  citas <- unique(sub('^@','',unlist(regmatches(t,gregexpr('@[[:alnum:]_]+',t)))))
  length(claves)==56 && !anyDuplicated(claves) && setequal(citas,claves)
})
prueba('Bibliografia','Matriz tematica y alcance declarado',{
  m <- leer('documentacion/matriz_revision_13g.csv'); e <- leer('documentacion/evidencia_13g.csv')
  objetivo <- m$clave[m$tipo=='article' & m$eje!='Metodologia']
  nrow(m)==60 && nrow(e)==50 && !anyDuplicated(e$clave) && setequal(objetivo,e$clave)
},'Contraste parcial, no lectura integral ni comprobacion del arbitraje')
prueba('Quarto','Sin rutas absolutas de Windows en los capitulos',
  !any(grepl('[A-Za-z]:[/\\\\]',unlist(lapply(qmd,texto)))))
prueba('Quarto','Once tablas y diez imagenes referenciadas',{
  t <- texto('capitulos/resultados.qmd')
  sum(grepl('^\\*\\*Tabla [0-9]+\\.',t))==11 && sum(grepl('^!\\[',t))==10
})
# 3. Consistencia de resultados agregados y microdatos reconstruidos.
prueba('Resultados','Archivos finales de tablas',{
  f <- list.files(F,pattern='^T[0-9]{2}_.*\\.csv$',full.names=TRUE)
  length(f)==12L && existe(c(f,file.path(F,'resumen_resultados.csv')))
})
prueba('Resultados','Diez figuras PNG finales',{
  f <- list.files('resultados/graficos/finales',pattern='\\.png$',full.names=TRUE)
  length(f)==10L && existe(f)
})
prueba('Resultados','Muestra y estimacion ponderada',{
  b <- readRDS('datos/procesados/base_modelos_ocupados.rds')
  r <- tab('resumen_resultados.csv')
  nrow(b)==161906 && length(unique(b$clave_provincia))==24 &&
    all(is.finite(b$fexp) & b$fexp>0) && all(b$calidad_empleo %in% 0:1) &&
    igual(weighted.mean(b$calidad_empleo,b$fexp)*100,r$empleo_adecuado_pct,1e-5) &&
    igual(r$empleo_adecuado_pct,38.50451,1e-5)
})
prueba('Resultados','Variacion provincial y cobertura',{
  b <- readRDS('datos/procesados/base_modelos_ocupados.rds')
  p <- tab('T04_resultados_provinciales.csv')
  nrow(p)==24 && sum(p$observaciones)==nrow(b) &&
    all(vapply(split(b$indice_turistico,b$clave_provincia),function(x)
      length(unique(x))==1L && all(is.finite(x)),logical(1)))
})
prueba('Resultados','Modelo M2: resumen coincide con tablas originales',{
  r <- tab('resumen_resultados.csv'); t <- leer('resultados/tablas/resultados_turismo_10.csv')
  m <- t[t$modelo=='M2' & t$inferencia=='HC1_provincia',]
  a <- leer('resultados/tablas/efectos_marginales_10.csv')
  a <- a[a$modelo=='M2' & a$inferencia=='HC1_provincia',]
  nrow(m)==1 && nrow(a)==1 && igual(r$coef_principal,m$coeficiente,1e-5) &&
    igual(r$ame_principal_pp,a$efecto_marginal_pp,1e-5) && igual(r$p_HC1,m$p_valor,1e-5)
})
prueba('Resultados','Sensibilidades y jackknife coinciden con resumen',{
  r <- tab('resumen_resultados.csv'); l <- tab('T09_influencia_provincial.csv')
  j <- leer('resultados/tablas/jackknife_provincial_11.csv'); rob <- tab('T08_robustez.csv')
  p <- l[l$provincia_excluida=='pichincha',]; g <- l[l$provincia_excluida=='galapagos',]
  al <- rob[rob$escenario=='Alojamiento ratificado',]
  nrow(l)==24 && nrow(j)==1 && nrow(p)==1 && nrow(g)==1 && nrow(al)==1 &&
    igual(r$p_jackknife,j$p_valor) && igual(r$ame_sin_pichincha_pp,p$efecto_marginal_pp) &&
    igual(r$p_sin_pichincha,p$p_valor) && igual(r$ame_sin_galapagos_pp,g$efecto_marginal_pp) &&
    r$exclusiones_positivas==sum(l$coeficiente>0) &&
    r$exclusiones_significativas_HC1==sum(l$p_valor<.05) &&
    j$p_valor>=.05 && p$p_valor>=.05 && al$p_valor>=.05
})
# 4. Inventario de archivos originales: comprobar huellas previamente registradas.
originales <- c('datos/originales/ENEMDU/BDDenemdu_personas_2025_anual.sav',
  'datos/originales/MINTUR/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx',
  'datos/originales/ESI/ESI2025.csv','datos/originales/Codigo_original/Base de datos.R')
md5_esperado <- c('77c44daf246ed1ea80cd150fecf590e3','406299114bd0fcafc232ba110fcc20af',
  NA_character_,'36a8e8c2f1d95c0b494fc4e29fea22ae')
md5_actual <- rep(NA_character_,length(originales)); presentes <- file.exists(originales)
md5_actual[presentes] <- unname(tools::md5sum(originales[presentes]))
inv <- data.frame(archivo=originales,bytes=file.info(originales)$size,
  md5_actual,md5_esperado,estado=ifelse(!presentes,'Faltante',ifelse(is.na(md5_esperado),
  'Huella registrada ahora',ifelse(md5_actual==md5_esperado,'Coincide','Revisar'))))
write.csv(inv,file.path(A,'huellas_originales_15.csv'),row.names=FALSE,na='')
prueba('Fuentes','Originales y huellas previamente registradas',
  existe(originales) && all(inv$estado %in% c('Coincide','Huella registrada ahora')),
  'La huella ESI se registra ahora; no se afirma comparacion con una huella anterior')
# 5. Verificar salidas renderizadas y sus componentes internos.
html <- file.path('_book',sub('\\.qmd$','.html',qmd))
word <- list.files('_book',pattern='\\.docx$',full.names=TRUE)
prueba('Render','Ocho paginas HTML',existe(html))
prueba('Render','Documento DOCX no vacio',length(word)==1 && existe(word))
prueba('Render','HTML contiene 56 entradas bibliograficas esperadas',{
  b <- texto('references.bib'); claves <- sub('^@[[:alpha:]]+\\{([^,]+),.*$','\\1',
    grep('^@[[:alpha:]]+\\{',b,value=TRUE))
  h <- paste(texto('_book/references.html'),collapse='\n')
  length(claves)==56 && all(vapply(claves,function(k)
    grepl(paste0('id="ref-',k,'"'),h,fixed=TRUE),logical(1)))
},'Si la version de Quarto usa otros identificadores, inspeccionar la pagina de referencias')
prueba('Render','Diez graficos copiados al libro HTML',{
  g <- list.files('resultados/graficos/finales',pattern='\\.png$',full.names=FALSE)
  copia <- list.files('_book',recursive=TRUE,full.names=TRUE,pattern='\\.png$')
  length(g)==10 && all(g %in% basename(copia))
})
prueba('Render','DOCX contiene XML y recursos de imagen',{
  stopifnot(length(word)==1); u <- unzip(word,list=TRUE)
  all(c('[Content_Types].xml','word/document.xml') %in% u$Name) &&
    sum(grepl('^word/media/',u$Name) & u$Length>0)>=10
})
prueba('Render','DOCX contiene al menos once tablas',{
  stopifnot(length(word)==1); con <- unz(word,'word/document.xml',open='r')
  x <- tryCatch(paste(readLines(con,warn=FALSE,encoding='UTF-8'),collapse=''),finally=close(con))
  length(regmatches(x,gregexpr('<w:tbl([[:space:]>])',x,perl=TRUE))[[1]])>=11
})
# 6. Pendientes reales: no convertir comprobaciones mecanicas en validacion cientifica.
anotar('Editorial','Inspeccion visual HTML y Word','Pendiente','Revisar legibilidad, saltos, formulas, tablas y referencias en ambos formatos')
anotar('Bibliografia','Lectura integral y pertinencia de 50 articulos','Pendiente','Contraste parcial registrado; 0 lecturas integrales confirmadas al cierre 13G')
anotar('Fuentes','Fecha de corte efectiva del catastro','Pendiente','Confirmar con ficha oficial y archivo original')
prueba('Fuentes','Proyecciones oficiales 2024/2025: 48 cifras',{
  p <- leer(file.path(A,'contraste_completo_inec_34b.csv'))
  nrow(p)==48 && isTRUE(all(p$coincide))
},'Evidencia conservada 34B; no reextrae el archivo oficial')
prueba('Inferencia','CR2 linealizado del coeficiente y cuatro metodos',{
  inf <- tab('T10_inferencia_modelo_principal.csv'); cr <- tab('T11_estado_CR2.csv')
  ev <- leer(file.path(A,'resultado_cr2_38b.csv')); ct <- leer(file.path(A,'controles_38c.csv'))
  z <- inf[inf$inferencia=='CR2 linealizado - Satterthwaite',]
  nrow(inf)==4 && nrow(z)==1 && nrow(cr)==1 && nrow(ev)==1 &&
    nrow(ct)==15 && isTRUE(all(ct$correcto)) && identical(cr$estado,'Calculado (linealizado)') &&
    igual(z$coeficiente,ev$coeficiente) && igual(z$error_estandar,ev$error_estandar) &&
    igual(z$gl,ev$grados_libertad) && igual(z$p_valor,ev$p_valor) &&
    igual(z$limite_inferior,ev$ic95_inferior) && igual(z$limite_superior,ev$ic95_superior) &&
    is.na(cr$efecto_marginal_pp)
},'Contraste de evidencia guardada; no reestima el modelo')
anotar('Inferencia','CR2 directo GLM y AME CR2','Limitacion','No calculados de forma equivalente; no se atribuye p CR2 del coeficiente al AME')
anotar('Inferencia','Interpretacion y causalidad','Limitacion','Exposicion provincial con 24 grupos; Taylor, HC1, CR2 linealizado y jackknife separados; los dos ultimos no significativos al 5%; sin identificacion causal')
anotar('Reproduccion','Reproduccion ampliada de Issue #1','Pendiente','La secuencia historica fue reproducida en copia local; falta repetir la ampliacion y verificar otro equipo y renv')
anotar('Repositorio','Publicacion de la ampliacion Issue #1','Pendiente','Verificar permisos de redistribucion, visibilidad y archivos antes de commit/push')
# 7. Inventarios y reporte; separar estados tecnicos de pendientes cientificos.
audit <- do.call(rbind,reg)
write.csv(audit,file.path(A,'auditoria_final_15.csv'),row.names=FALSE,fileEncoding='UTF-8')
arch <- c(qmd,'_quarto.yml','references.bib',html,word)
write.csv(data.frame(archivo=arch,existe=file.exists(arch),bytes=file.info(arch)$size),
  file.path(A,'inventario_documentos_15.csv'),row.names=FALSE,na='')
resumen <- as.data.frame(table(audit$estado),stringsAsFactors=FALSE)
names(resumen) <- c('estado','cantidad')
write.csv(resumen,file.path(A,'resumen_auditoria_15.csv'),row.names=FALSE)
writeLines(enc2utf8(c('# Auditoría final — etapa 15','',
  'Auditoría técnica de una versión de revisión académica; no certifica la validez científica.', '',
  paste0('- ',audit$area,' / ',audit$control,': ',audit$estado,'. ',audit$detalle), '',
  'La revisión visual y documental es indispensable antes de la entrega.')),
  'documentacion/auditoria_final_15.md',useBytes=TRUE)
capture.output(sessionInfo(),file=file.path(A,'sessionInfo_15.txt'))
print(audit[c('area','control','estado')],row.names=FALSE)
print(resumen,row.names=FALSE)
if(any(audit$estado=='Revisar')) cat('\nCONTROLES PARA REVISAR:\n')
if(any(audit$estado=='Revisar')) print(audit[audit$estado=='Revisar',],row.names=FALSE)
cat('\nSCRIPT 15 COMPLETADO: AUDITORIA REGISTRADA\n')
cat('NO EQUIVALE A APROBACION CIENTIFICA FINAL\n')
cat('No se reestimaron modelos ni se modificaron bases o capitulos.\n')
})
