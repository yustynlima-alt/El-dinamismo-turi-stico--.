# SCRIPT 99D - REANUDAR DESDE DISENO MUESTRAL Y CORREGIR CONDACT
# Ejecutar en el proyecto principal con renv activo.
# Conserva etapas exitosas de ESTA copia; no copia microdatos ni reinstala paquetes.
# Corrige exclusivamente la conversion de condact en scripts 08 y 11, con respaldo.
# No reemplaza bases ni documentos del proyecto principal.
local({
  raiz <- normalizePath(getwd(), winslash='/', mustWork=TRUE)
  A <- file.path(raiz,'resultados/auditoria')
  dir.create(A,recursive=TRUE,showWarnings=FALSE)
  okfile <- function(p) length(p)>0 && all(file.exists(p)) &&
    all(!is.na(file.info(p)$size) & file.info(p)$size>0)
  leer <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,
                               fileEncoding='UTF-8')
  inv <- leer(file.path(A,'inventario_scripts_99a.csv'))
  stopifnot(nrow(inv)==22,all(inv$estado=='Correcto'),
            !anyDuplicated(inv$etapa),okfile(inv$archivo),
            okfile(c('_quarto.yml','renv.lock')))
  invisible(lapply(inv$archivo,function(p) parse(file=p,encoding='UTF-8')))
  stopifnot(requireNamespace('renv',quietly=TRUE),
            requireNamespace('jsonlite',quietly=TRUE))
  lock <- jsonlite::fromJSON('renv.lock',simplifyVector=FALSE)
  libs <- normalizePath(.libPaths(),winslash='/',mustWork=TRUE)
  paquetes <- names(lock$Packages)
  versiones <- vapply(paquetes,function(p) {
    tryCatch(as.character(packageVersion(p)),error=function(e) NA_character_)
  },character(1))
  esperadas <- vapply(lock$Packages,function(p) as.character(p$Version),character(1))
  # Comparar versiones numericas de R, no representaciones de texto.
  # Ejemplo: 2.23-26 y 2.23.26 representan la misma version.
  misma_version <- function(instalada, esperada) {
    if(is.na(instalada) || is.na(esperada)) return(FALSE)
    tryCatch(isTRUE(package_version(instalada) == package_version(esperada)),
             error=function(e) FALSE)
  }
  stopifnot(misma_version('2.23.26','2.23-26'),
            misma_version('2016.8.1.1','2016.8-1.1'),
            !misma_version('1.7.4','1.7-5'),
            !misma_version(NA_character_,'1.7-5'))
  deps <- data.frame(paquete=paquetes,esperada=unname(esperadas),
    instalada=unname(versiones),
    coincide=unname(mapply(misma_version,versiones,esperadas,USE.NAMES=FALSE)))
  write.csv(deps,file.path(A,'dependencias_99b.csv'),row.names=FALSE)
  if(any(!deps$coincide)) {
    print(deps[!deps$coincide,],row.names=FALSE)
    stop('Dependencias diferentes a renv.lock. Revisar antes de reproducir.')
  }
  cat('DEPENDENCIAS CONCORDANTES:',nrow(deps),'de',nrow(deps),'\n')
  Rexe <- file.path(R.home('bin'),if(.Platform$OS.type=='windows') 'Rscript.exe' else 'Rscript')
  quarto <- unname(Sys.which('quarto'))
  stopifnot(file.exists(Rexe),nzchar(quarto))
  # Congelar las salidas de referencia ANTES de comenzar.
  refdir <- 'resultados/tablas/finales'
  ref <- list.files(refdir,pattern='^(T[0-9]{2}_.*|resumen_resultados)\\.csv$',full.names=TRUE)
  stopifnot(length(ref)==13,okfile(ref))
  referencias <- setNames(lapply(ref,leer),basename(ref))
  # Reanudar exclusivamente la copia indicada; nunca crear otra copia.
  previa <- getOption('turismo.copia.99b',NULL)
  stopifnot(is.character(previa),length(previa)==1L,dir.exists(previa))
  copia <- normalizePath(previa,winslash='/',mustWork=TRUE)
  stopifnot(identical(dirname(copia),dirname(raiz)),
    grepl('^Turismo_Empleo_reproduccion_[0-9]{8}_[0-9]{6}$',basename(copia)),
    !identical(copia,raiz))
  # Confirmar los archivos de entrada y scripts de la copia, sin duplicarlos.
  ins <- c(inv$archivo,'renv.lock','datos/BASE DE DATOS.xlsx',
    'datos/originales/ENEMDU/BDDenemdu_personas_2025_anual.sav',
    'datos/originales/MINTUR/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx',
    'datos/originales/ESI/ESI2025.csv',
    'datos/originales/Codigo_original/Base de datos.R',
    'documentacion/matriz_candidatas_13c.csv',
    'documentacion/metadatos_nuevos_13c.csv')
  stopifnot(okfile(ins),okfile(file.path(copia,ins)),
    all(file.info(ins)$size==file.info(file.path(copia,ins))$size))
  pequenos <- ins[!grepl('^datos/originales/ESI/',ins)]
  stopifnot(identical(unname(tools::md5sum(pequenos)),
                      unname(tools::md5sum(file.path(copia,pequenos)))))
  anterior <- file.path(A,'ejecucion_99b.csv')
  stopifnot(okfile(anterior))
  historial <- leer(anterior)
  # Conservar unicamente etapas exitosas con logs de ESTA copia y marca de cierre.
  logs_previos <- vapply(historial$log,function(p) {
    if(is.na(p)||!file.exists(p)) return(FALSE)
    z <- normalizePath(p,winslash='/',mustWork=TRUE)
    startsWith(z,paste0(copia,'/')) &&
      any(grepl('ETAPA_FINALIZADA_99B',readLines(z,warn=FALSE),fixed=TRUE))
  },logical(1))
  registros <- historial[historial$estado=='Correcto' & logs_previos,]
  obligatorias <- c('01','02','03','05A','05B','06','07')
  stopifnot(all(obligatorias %in% registros$etapa), !anyDuplicated(registros$etapa))
  rutas_modelos <- file.path(copia,'datos/procesados',c('base_modelos_diseno.rds',
    'base_modelos_ocupados.rds','turismo_indice_provincial.rds'))
  stopifnot(okfile(rutas_modelos))
  cat('\nREANUDANDO COPIA:',copia,'\n')
  cat('ETAPAS YA REPRODUCIDAS:',paste(registros$etapa,collapse=', '),'\n')
  # Conversion de los CODIGOS almacenados, nunca de las etiquetas ni niveles internos.
  codigo_condact_99d <- function(x) {
    if(is.factor(x)) x <- as.character(x)
    if(inherits(x,'vctrs_vctr')) x <- vctrs::vec_data(x)
    stopifnot(is.numeric(x) || is.character(x))
    z <- suppressWarnings(as.numeric(trimws(as.character(x))))
    stopifnot(all(is.na(x) | !is.na(z)))
    z
  }
  # Confirmar el comportamiento con las clases que pueden resultar de SPSS.
  stopifnot(identical(codigo_condact_99d(c('01','2','6',NA)),c(1,2,6,NA_real_)),
            identical(codigo_condact_99d(factor(c('1','6'))),c(1,6)))
  # Validar sin reescribir los RDS: mismo dominio y misma variable dependiente.
  b <- readRDS(rutas_modelos[1]); x <- b$condact
  cat('\nCLASE DE CONDACT:',paste(class(x),collapse=', '),'; tipo:',typeof(x),'\n')
  z <- codigo_condact_99d(x); d <- b$dominio_ocupados
cat("\n===== DISTRIBUCION REAL DE CONDACT =====\n")
print(attr(x, "labels"))
print(table(condact = z, ocupado = d, useNA = "ifany"))
  stopifnot(nrow(b)==334786, length(z)==nrow(b), !anyNA(d),
    sum(d)==161906, all(z[d] %in% 1:6),
    sum(d & z %in% 1:5)==161456, sum(d & z %in% 6)==450,
    all(b$calidad_empleo[d]==as.integer(z[d]==1)),
    abs(weighted.mean(b$calidad_empleo[d],b$fexp[d])*100-38.50451)<1e-5)
  cat('CODIGOS CONDACT ENTRE OCUPADOS:\n'); print(table(z[d],useNA='ifany'))
  rm(b,x,z,d); invisible(gc())
  b <- readRDS(rutas_modelos[2]); z <- codigo_condact_99d(b$condact)
  stopifnot(nrow(b)==161906, length(z)==nrow(b),all(z %in% 1:6),
    sum(z %in% 1:5)==161456,sum(z==6)==450,
    all(b$calidad_empleo==as.integer(z==1)),
    abs(weighted.mean(b$calidad_empleo,b$fexp)*100-38.50451)<1e-5)
  rm(b,z); invisible(gc())
  cat('MUESTRA CONSERVADA: 161906 ocupados, 161456 clasificados, 450 no clasificados.\n')
  # Corregir los archivos reales de la instalacion, no sustituirlos por versiones antiguas.
  # Se prepara y analiza la sintaxis de ambas correcciones ANTES de escribir.
  etapas_patch <- c('08','11')
  originales <- c('as.numeric(condact) %in% 1:5','as.numeric(base$condact) %in% 1:5')
  cambios <- c('codigo_condact_99d(condact) %in% 1:5',
               'codigo_condact_99d(base$condact) %in% 1:5')
  helper <- c('# Conversion de codigos CONDACT: preserva los valores SPSS, no sus etiquetas.',
    deparse(codigo_condact_99d, width.cutoff=100L))
  helper[2] <- paste0('codigo_condact_99d <- ',helper[2])
  sello <- format(Sys.time(),'%Y%m%d_%H%M%S')
  logs <- file.path(copia,paste0('logs_99d_',sello))
  stopifnot(!dir.exists(logs),dir.create(logs))
  stopifnot(file.copy(anterior,file.path(logs,'ejecucion_anterior.csv'),overwrite=FALSE))
  parches <- list()
  for(i in seq_along(etapas_patch)) {
    e <- etapas_patch[i]; p <- inv$archivo[match(e,inv$etapa)]
    txt <- readLines(p,encoding='UTF-8',warn=FALSE)
    k <- grep(originales[i],txt,fixed=TRUE)
    if(length(k)==0 && any(grepl(cambios[i],txt,fixed=TRUE)) &&
       any(grepl('codigo_condact_99d <- function',txt,fixed=TRUE))) {
      cat('CORRECCION YA PRESENTE:',p,'\n'); next
    }
    if(length(k)!=1 || any(grepl('codigo_condact_99d <-',txt,fixed=TRUE))) {
      stop(paste('No se pudo identificar una conversion unica en',p,
                 '; no se escriben parches.'))
    }
    if(e %in% registros$etapa) stop(paste('Etapa ya completada requiere revision:',e))
    txt[k] <- sub(originales[i],cambios[i],txt[k],fixed=TRUE)
    nuevo <- c(helper,'',txt)
    tmp <- tempfile(fileext='.R')
    writeLines(enc2utf8(nuevo),tmp,useBytes=TRUE)
    invisible(parse(file=tmp,encoding='UTF-8'))
    parches[[p]] <- tmp
  }
  if(length(parches)) {
    respaldo <- file.path(raiz,'respaldo',paste0('antes_99d_',sello))
    dir.create(respaldo,recursive=TRUE)
    for(p in names(parches)) {
      stopifnot(file.copy(p,file.path(respaldo,paste0('principal_',basename(p))),overwrite=FALSE),
        file.copy(file.path(copia,p),file.path(respaldo,paste0('copia_',basename(p))),overwrite=FALSE))
    }
    for(p in names(parches)) {
      stopifnot(file.copy(parches[[p]],p,overwrite=TRUE),
                file.copy(parches[[p]],file.path(copia,p),overwrite=TRUE),
                identical(unname(tools::md5sum(p)),unname(tools::md5sum(file.path(copia,p)))))
      cat('CONVERSION CORREGIDA:',p,'\n')
    }
    unlink(unlist(parches))
    cat('RESPALDO:',respaldo,'\n')
  }
  # Mantener registro de las correcciones y alcance, sin modificar resultados de referencia.
  writeLines(enc2utf8(c(paste('Copia:',copia),
    '01-03, 05A, 05B, 06 y 07 reproducidos previamente en esta copia.',
    'Se corrige la conversion de condact en 08 y 11; se comprueban 161456 clasificados.',
    'Se reanuda desde la primera etapa no completada; 04 y 13A-13C son antecedentes fijos.',
    'No se copian RDS procesados ni resultados finales del proyecto principal.',
    'Se usa la biblioteca renv instalada.')),
    file.path(A,'alcance_reproduccion_99b.txt'),useBytes=TRUE)
  wrapper <- file.path(copia,'ejecutar_etapa_99d.R')
  writeLines(c(paste0('.libPaths(',paste(capture.output(dput(libs)),collapse=' '),')'),
    'local({',
    '  args <- commandArgs(trailingOnly=TRUE)',
    '  stopifnot(length(args)==1L, file.exists(args[1]))',
    '  source(args[1],local=.GlobalEnv,encoding="UTF-8")',
    '  cat("\\nETAPA_FINALIZADA_99B\\n")',
    '})'),wrapper,useBytes=TRUE)
  guardar <- function() write.csv(registros,file.path(A,'ejecucion_99b.csv'),row.names=FALSE)
  ejecutar <- function(etapa,exe,args,archivo,marca=FALSE) {
    log <- file.path(logs,paste0(etapa,'.log'))
    cat('\nEJECUTANDO',etapa,archivo,'\n'); flush.console()
    inicio <- Sys.time()
    status <- tryCatch(system2(exe,args=args,stdout=log,stderr=log,wait=TRUE),
                       error=function(e) {cat(conditionMessage(e),file=log,append=TRUE); 999L})
    fin <- difftime(Sys.time(),inicio,units='secs')
    correcto <- isTRUE(status==0L) && (!marca ||
      any(grepl('ETAPA_FINALIZADA_99B',readLines(log,warn=FALSE),fixed=TRUE)))
    registros <<- rbind(registros[registros$etapa!=etapa,],data.frame(etapa=etapa,archivo=archivo,
      estado=if(correcto) 'Correcto' else 'Revisar',segundos=as.numeric(fin),log=log))
    guardar()
    if(!correcto) {
      if(file.exists(log)) cat(paste(tail(readLines(log,warn=FALSE),60),collapse='\n'),'\n')
      stop(paste('Etapa interrumpida:',etapa,'Log:',log))
    }
    cat('CORRECTO:',etapa,'\n'); flush.console()
    invisible(gc())
  }
  wd0 <- getwd()
  tryCatch({
  setwd(copia)
  correr <- function(e) {
    p <- inv$archivo[match(e,inv$etapa)]
    ejecutar(e,Rexe,c('--vanilla',shQuote(wrapper),shQuote(p)),p,TRUE)
  }
  etapas <- c('08','09','10','11','12','13D','13E','13F','13G','14')
  # Reanudar a partir de la primera etapa sin cierre correcto. No repetir las anteriores.
  for(e in etapas) {
    if(e %in% registros$etapa) cat('CONSERVADA:',e,'\n') else correr(e)
  }
  # Verificar la correccion YAML antes de renderizar.
  y <- readLines('_quarto.yml',encoding='UTF-8',warn=FALSE)
  stopifnot(!any(grepl(': (yes|no)[[:space:]]*$',y)))
  ejecutar('render',quarto,'render','quarto render')
  stopifnot(okfile('_book/index.html'),
    okfile(list.files('_book',pattern='\\.docx$',full.names=TRUE)))
  p15 <- inv$archivo[match('15',inv$etapa)]
  ejecutar('15',Rexe,c('--vanilla',shQuote(wrapper),shQuote(p15)),p15,TRUE)
  # Comparacion de las 13 tablas de referencia: tolerancia numerica,
  # igualdad textual, orden, dimensiones y nombres de columnas.
  comparacion <- do.call(rbind,lapply(names(referencias),function(n) {
    a <- referencias[[n]]; b <- leer(file.path(refdir,n))
    z <- all.equal(a,b,tolerance=1e-7,check.attributes=TRUE)
    data.frame(archivo=n,coincide=isTRUE(z),
      detalle=if(isTRUE(z)) 'OK' else paste(z,collapse='; '))
  }))
  write.csv(comparacion,file.path(A,'comparacion_tablas_99b.csv'),row.names=FALSE)
  audit <- leer('resultados/auditoria/auditoria_final_15.csv')
  print(comparacion,row.names=FALSE)
  print(table(audit$estado))
  cat('\nCOPIA DE REPRODUCCION:',copia,'\n')
  if(all(comparacion$coincide) && !any(audit$estado=='Revisar') &&
      !any(audit$estado=='Pendiente' & audit$control=='Generador YAML 14')) {
    cat('99B: REPRODUCCION COMPUTACIONAL CONCORDANTE EN LA COPIA.\n')
  } else {
    cat('99B: SE COMPLETO LA EJECUCION, PERO EXISTEN DIFERENCIAS O CONTROLES A REVISAR.\n')
  }
  cat('No acredita lectura integral de articulos ni elimina limitaciones cientificas.\n')
  cat('No se reemplazaron las bases ni los documentos del proyecto principal.\n')
  },finally=setwd(wd0))
})
