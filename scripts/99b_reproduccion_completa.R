# SCRIPT 99B - REPRODUCCION COMPUTACIONAL EN COPIA INDEPENDIENTE
# Ejecutar desde la raiz del proyecto, con renv activado.
# Requiere espacio libre (recomendados al menos 10 GB) en el disco del proyecto.
# No instala paquetes, no hace git push, no sobreescribe el informe original.
# Se reejecutan 01, 02, 05A-12, 13D-13G, 14, render y 15.
# 03-04 y 13A-13C se conservan como antecedentes documentales.
# Para reutilizar una copia ya creada, definir options(turismo.copia.99b = ruta).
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
  insumos <- c('datos/BASE DE DATOS.xlsx',
    'datos/originales/ENEMDU/BDDenemdu_personas_2025_anual.sav',
    'datos/originales/MINTUR/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx',
    'datos/originales/ESI/ESI2025.csv',
    'datos/originales/Codigo_original/Base de datos.R',
    'documentacion/matriz_candidatas_13c.csv',
    'documentacion/metadatos_nuevos_13c.csv')
  stopifnot(okfile(insumos))
  # Los antecedentes exploratorios se congelan, no se copian modelos ni tablas finales.
  doc <- c('matriz_fuentes.csv','plantilla_poblacion_provincial.csv',
           'diccionario_metodologico.csv')
  doc <- file.path('documentacion',doc)
  doc <- doc[file.exists(doc)]
  prev <- file.path('resultados/auditoria',c('diccionario_variables.csv',
    'cobertura_provincial.csv','consistencia_turismo.csv','inventario_base.csv'))
  prev <- prev[file.exists(prev)]
  # Crear una copia nueva o reutilizar exclusivamente una copia hermana existente.
  sello <- format(Sys.time(),'%Y%m%d_%H%M%S')
  previa <- getOption('turismo.copia.99b', NULL)
  reusar <- !is.null(previa)
  if(reusar) {
    stopifnot(is.character(previa),length(previa)==1L,dir.exists(previa))
    copia <- normalizePath(previa,winslash='/',mustWork=TRUE)
    stopifnot(identical(dirname(copia),dirname(raiz)),
      grepl('^Turismo_Empleo_reproduccion_[0-9]{8}_[0-9]{6}$',basename(copia)),
      !identical(copia,raiz),file.exists(file.path(copia,'ejecutar_etapa_99b.R')))
    # Esta reanudacion corresponde al fallo inicial antes de generar bases.
    stopifnot(!length(list.files(file.path(copia,'datos/procesados'),
      recursive=TRUE,all.files=FALSE)))
    cat('REUTILIZANDO COPIA EXISTENTE; no se duplican los originales.\n')
  } else {
    copia <- file.path(dirname(raiz),paste0('Turismo_Empleo_reproduccion_',sello))
    stopifnot(!dir.exists(copia),dir.create(copia,recursive=TRUE))
  }
  cat('\nCOPIA INDEPENDIENTE:',copia,'\n')
  for(p in c('scripts','datos/procesados','resultados/auditoria','resultados/tablas',
             'resultados/modelos','resultados/graficos','documentacion','respaldo'))
    dir.create(file.path(copia,p),recursive=TRUE,showWarnings=FALSE)
  copiar <- function(p) {
    dest <- file.path(copia,p)
    dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE)
    fuente <- file.path(raiz,p)
    if(file.exists(dest)) {
      stopifnot(reusar,!dir.exists(dest),
        file.info(fuente)$size==file.info(dest)$size)
      if(grepl('^scripts/|\\.lock$|\\.yml$',p)) {
        stopifnot(unname(tools::md5sum(fuente))==unname(tools::md5sum(dest)))
      }
    } else stopifnot(file.copy(fuente,dest,overwrite=FALSE))
    stopifnot(file.info(fuente)$size==file.info(dest)$size)
  }
  # Copiar originales completos, incluidos insumos auxiliares que pudieran existir.
  orig <- list.files('datos/originales',recursive=TRUE,full.names=TRUE,all.files=FALSE)
  # Poblacion extraida previamente por 07 es una salida, no una entrada de prueba.
  orig <- orig[!grepl('proyecciones_extraidas_pobecu\\.csv$',orig)]
  ins <- unique(c(insumos,orig,doc,prev,inv$archivo,'_quarto.yml','renv.lock'))
  ins <- ins[!dir.exists(ins)]
  for(p in ins) copiar(p)
  writeLines(enc2utf8(c(paste('Copia:',copia),
    'Se reejecutan 01 y 02 para reconstruir base_provisional.rds.',
    'Se congelan antecedentes 03-04 y metadatos bibliograficos 13C.',
    'No se copiaron bases procesadas ni resultados finales.',
    'La biblioteca renv instalada se usa en modo de lectura.')),
    file.path(A,'alcance_reproduccion_99b.txt'),useBytes=TRUE)
  write.csv(data.frame(archivo=ins,bytes=file.info(ins)$size),
    file.path(A,'insumos_reproduccion_99b.csv'),row.names=FALSE)
  # Hijo independiente para liberar memoria al terminar cada etapa.
  # Se reutilizan las bibliotecas ya instaladas del proyecto principal.
  wrapper <- file.path(copia,'ejecutar_etapa_99b.R')
  writeLines(c(paste0('.libPaths(',paste(capture.output(dput(libs)),collapse=' '),')'),
    'local({',
    '  args <- commandArgs(trailingOnly=TRUE)',
    '  stopifnot(length(args)==1L, file.exists(args[1]))',
    '  source(args[1],local=.GlobalEnv,encoding="UTF-8")',
    '  cat("\\nETAPA_FINALIZADA_99B\\n")',
    '})'),wrapper,useBytes=TRUE)
  registros <- data.frame(etapa=character(),archivo=character(),estado=character(),
                           segundos=numeric(),log=character())
  logs <- file.path(copia,paste0('logs_99b_',sello))
  stopifnot(!dir.exists(logs),dir.create(logs))
  anterior <- file.path(A,'ejecucion_99b.csv')
  if(file.exists(anterior)) {
    stopifnot(file.copy(anterior,file.path(logs,'ejecucion_anterior.csv'),overwrite=FALSE))
  }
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
    registros <<- rbind(registros,data.frame(etapa=etapa,archivo=archivo,
      estado=if(correcto) 'Correcto' else 'Revisar',segundos=as.numeric(fin),log=log))
    guardar()
    if(!correcto) {
      if(file.exists(log)) cat(paste(tail(readLines(log,warn=FALSE),25),collapse='\n'),'\n')
      stop(paste('Etapa interrumpida:',etapa,'Log:',log))
    }
    cat('CORRECTO:',etapa,'\n'); flush.console()
    invisible(gc())
  }
  wd0 <- getwd()
  tryCatch({
  setwd(copia)
  etapas <- c('01','02','05A','05B','06','07','08','09','10','11','12',
              '13D','13E','13F','13G','14')
  for(e in etapas) {
    p <- inv$archivo[match(e,inv$etapa)]
    ejecutar(e,Rexe,c('--vanilla',shQuote(wrapper),shQuote(p)),p,TRUE)
    if(e=='02') {
      stopifnot(okfile('datos/procesados/base_provisional.rds'))
      cat('BASE PROVISIONAL RECONSTRUIDA EN LA COPIA.\n')
    }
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
