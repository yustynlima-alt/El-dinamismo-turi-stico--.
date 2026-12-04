# SCRIPT 99A: INVENTARIO PREVIO A LA REPRODUCCION
# Ejecutar desde la raiz del proyecto. No estima ni modifica bases.
local({
  stopifnot(file.exists('_quarto.yml'))
  dir.create('resultados/auditoria', recursive=TRUE, showWarnings=FALSE)
  etapas <- c('01','02','03','04','05A','05B','06','07','08','09','10','11',
              '12','13A','13B','13C','13D','13E','13F','13G','14','15')
  patrones <- c('^01_', '^02_', '^03_', '^04_', '^05(a)?_', '^05b_',
                '^06_', '^07_', '^08_', '^09_', '^10_', '^11_', '^12_',
                '^13(a)?_', '^13b_', '^13c_', '^13d_', '^13e_', '^13f_',
                '^13g_', '^14_', '^15_')
  archivos <- list.files('scripts', pattern='\\.[rR]$', full.names=TRUE)
  inventario <- do.call(rbind,lapply(seq_along(etapas),function(i) {
    p <- archivos[grepl(patrones[i],basename(archivos),ignore.case=TRUE)]
    if(!length(p)) return(data.frame(etapa=etapas[i],archivo='',bytes=0,
                                     estado='Faltante',detalle=''))
    do.call(rbind,lapply(p,function(f) {
      n <- file.info(f)$size
      rev <- tryCatch({
        stopifnot(!is.na(n),n>0)
        expr <- parse(file=f,encoding='UTF-8')
        if(!length(expr)) stop('Sin expresiones ejecutables')
        'OK'
      },error=function(e) conditionMessage(e))
      estado <- if(rev!='OK') 'Revisar' else if(length(p)>1) 'Duplicado' else 'Correcto'
      data.frame(etapa=etapas[i],archivo=f,bytes=n,estado=estado,detalle=rev)
    }))
  }))
  write.csv(inventario,'resultados/auditoria/inventario_scripts_99a.csv',
            row.names=FALSE,fileEncoding='UTF-8')
  cat('\nINVENTARIO DE SCRIPTS\n'); print(inventario,row.names=FALSE)
  cat('\nESTADO DE LOS ARCHIVOS DE ENTRADA\n')
  entradas <- c('renv.lock','_quarto.yml',
    'datos/BASE DE DATOS.xlsx',
    'datos/originales/ENEMDU/BDDenemdu_personas_2025_anual.sav',
    'datos/originales/MINTUR/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx',
    'datos/originales/ESI/ESI2025.csv',
    'datos/originales/Codigo_original/Base de datos.R')
  ins <- data.frame(archivo=entradas,existe=file.exists(entradas),
                    bytes=file.info(entradas)$size)
  print(ins,row.names=FALSE)
  write.csv(ins,'resultados/auditoria/entradas_99a.csv',row.names=FALSE)
  cat('\nR: ',R.version.string,'\n',sep='')
  cat('Quarto en PATH: ',Sys.which('quarto'),'\n',sep='')
  cat('Renv disponible: ',requireNamespace('renv',quietly=TRUE),'\n',sep='')
  cat('\nRESUMEN\n'); print(table(inventario$estado))
  if(all(inventario$estado=='Correcto') && all(ins$existe & !is.na(ins$bytes) & ins$bytes>0)) {
    cat('\nINVENTARIO COMPLETO: falta revisar dependencias y ejecutar la reproduccion.\n')
  } else {
    cat('\nINVENTARIO CON PENDIENTES: no se inicia la reproduccion.\n')
  }
  cat('SCRIPT 99A COMPLETADO: no se reestimaron modelos.\n')
})
