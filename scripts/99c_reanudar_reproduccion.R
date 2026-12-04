# SCRIPT 99C - REANUDAR REPRODUCCION COMPUTACIONAL
# Ejecutar desde el proyecto principal, con renv activo y la opcion turismo.copia.99b.
# Reutiliza la copia que ya termino 01, 02 y 05A; ejecuta 03 y continua desde 05B.
# No crea una nueva copia, no instala paquetes ni escribe bases del proyecto principal.
# No ejecuta 04 (auditoria de originales ya disponibles) ni 13A-13C (metadatos congelados).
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
  stopifnot(all(c('01','02','05A') %in% registros$etapa))
  stopifnot(okfile(file.path(copia,c('datos/procesados/base_provisional.rds',
    'datos/procesados/base_laboral_reconstruida.rds',
    'datos/procesados/base_diseno_completa.rds',
    'datos/procesados/oferta_turistica_reconstruida.rds'))))
  # En esta version se reanuda el fallo de 05B; no se usan resultados de otras copias.
  stopifnot(!any(registros$etapa %in% c('05B','06','07','08','09','10','11','12','13D','13E','13F','13G','14','15')))
  cat('\nREANUDANDO COPIA:',copia,'\n')
  cat('ETAPAS YA REPRODUCIDAS: 01, 02, 05A.\n')
  # Localizar la etapa productora del insumo sin copiar un RDS del proyecto principal.
  codigo03 <- readLines(file.path(copia,inv$archivo[match('03',inv$etapa)]),encoding='UTF-8',warn=FALSE)
  codigo04 <- readLines(file.path(copia,inv$archivo[match('04',inv$etapa)]),encoding='UTF-8',warn=FALSE)
  marca <- 'turismo_revision.rds'
  cat('\nREFERENCIAS AL ARCHIVO EN SCRIPT 03:\n'); print(grep(marca,codigo03,fixed=TRUE,value=TRUE))
  cat('REFERENCIAS AL ARCHIVO EN SCRIPT 04:\n'); print(grep(marca,codigo04,fixed=TRUE,value=TRUE))
  sello <- format(Sys.time(),'%Y%m%d_%H%M%S')
  logs <- file.path(copia,paste0('logs_99c_',sello))
  stopifnot(!dir.exists(logs),dir.create(logs))
  stopifnot(file.copy(anterior,file.path(logs,'ejecucion_anterior.csv'),overwrite=FALSE))
  writeLines(enc2utf8(c(paste('Copia:',copia),
    'Se reanudan las etapas 03 y 05B-15. 01, 02 y 05A ya ejecutadas en esta copia.',
    '04 y 13A-13C permanecen como antecedentes documentales.',
    'No se copian bases procesadas ni resultados finales del proyecto principal.',
    'Se usa la biblioteca renv instalada. No se reinstalan paquetes.')),
    file.path(A,'alcance_reproduccion_99b.txt'),useBytes=TRUE)
  wrapper <- file.path(copia,'ejecutar_etapa_99c.R')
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
      if(file.exists(log)) cat(paste(tail(readLines(log,warn=FALSE),25),collapse='\n'),'\n')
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
  # 03 se habia omitido por error. Verificar que genere la referencia requerida.
  insumos05a <- c('datos/procesados/base_provisional.rds','datos/procesados/turismo_provincial.rds')
  stopifnot(okfile(insumos05a))
  huella_antes <- unname(tools::md5sum(insumos05a))
  if(!'03' %in% registros$etapa || !okfile('datos/procesados/turismo_revision.rds')) correr('03')
  if(!okfile('datos/procesados/turismo_revision.rds')) {
    stop('El script 03 no genero turismo_revision.rds. Revisar las referencias impresas y el log de 03; no se ejecutara 05B.')
  }
  cat('REFERENCIA TURISTICA RECONSTRUIDA EN LA COPIA.\n')
  # Si 03 modifica el insumo laboral de 05A, reproducir esa etapa otra vez.
  if(!identical(huella_antes,unname(tools::md5sum(insumos05a)))) {
    cat('Un insumo de 05A cambio: se reejecuta 05A.\n'); correr('05A')
  }
  # Si 03 no cambia el insumo laboral, se conserva la salida recien reconstruida.
  etapas <- c('05B','06','07','08','09','10','11','12','13D','13E','13F','13G','14')
  for(e in etapas) correr(e)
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
