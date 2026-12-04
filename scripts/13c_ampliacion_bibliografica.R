# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 13C: AMPLIACION BIBLIOGRAFICA - CANDIDATOS Y METADATOS
# No modifica capitulos, referencias originales ni bases econometricas.
stopifnot(file.exists("_quarto.yml"))
for (p in c("documentacion", "resultados/auditoria", "documentacion/cache_crossref")) {
  dir.create(p, recursive=TRUE, showWarnings=FALSE)
}
# 1. Inventario previo y nuevos candidatos. El conteo no equivale a lectura.
ruta <- "documentacion/matriz_contraste_13b.csv"
stopifnot(file.exists(ruta))
prev <- read.csv(ruta, stringsAsFactors=FALSE, fileEncoding="UTF-8", na.strings="")
stopifnot(nrow(prev)==21, sum(prev$tipo=="article")==15)
# Una fila por referencia para evitar el limite de la consola.
texto <- paste(c(
  "clave\tdoi\ttitulo_candidato\teje\tuso_propuesto",
  "faber2019\t10.1257/aer.20161434\tTourism and Economic Development: Evidence from Mexico's Coastline\tTurismo y territorio\tDesarrollo local y efectos economicos; no equivale a empleo adecuado.",
  "marquez2024\t10.22136/est20242018\tCondiciones laborales en el sector turístico: una propuesta de operacionalización para América Latina\tCalidad laboral\tDefiniciones multidimensionales y pertinencia regional.",
  "bulchand_calidad\t10.1108/TR-07-2023-0494\tIs tourism development associated with employment of low quality?\tCalidad laboral\tComparacion directa de intensidad turistica regional y calidad del empleo; priorizar lectura.",
  "genero_indice\t10.1016/j.tourman.2015.05.025\tGender differences in the hospitality industry: A Job quality index\tCalidad laboral\tDiferencias de calidad por genero en hoteleria.",
  "alpes_empleo\t10.1080/1331677X.2022.2080737\tThe relationship between tourism and employment: evidence from the Alps-Adriatic country\tTurismo y empleo\tEmpleo agregado y dinamica temporal; no extrapolar a Ecuador.",
  "choy1995\t10.1016/0261-5177(94)00023-4\tThe quality of tourism employment\tCalidad laboral\tAntecedente clasico sobre remuneraciones y satisfaccion laboral.",
  "atraccion_hotel\t10.1016/j.tourman.2024.104888\tHospitality industry attraction: The effect of job openings and employee wages in the United States\tCalidad laboral\tSalarios y atraccion de trabajadores en hoteleria.",
  "suecia_regional\t10.1080/09669582.2021.1924757\tThe socio-economic impact of regional tourism: an occupation-based modelling perspective from Sweden\tTurismo y territorio\tHeterogeneidad territorial y ocupacional del empleo e ingresos.",
  "trabajo_decente_hotel\t10.3390/su16198428\tWorking Conditions in the Hospitality Industry: The Case for a Fair and Decent Work Agenda\tCalidad laboral\tCondiciones de trabajo y agenda de empleo decente.",
  "subsectores_ingresos\t10.3390/math9222844\tEmployment in Tourism Industries: Are There Subsectors with a Potentially Higher Level of Income?\tTurismo y empleo\tDiferencias entre subsectores; distinguir ingresos turisticos y laborales.",
  "carriel_informalidad\t10.38191/iirr-jorr.24.062\tJob quality in the shadow of informality: the mediating role of education. A regional analysis in Ecuador between 2014 to 2019\tMercado laboral Ecuador\tEducacion, informalidad y calidad laboral en regiones ecuatorianas.",
  "brecha_espana\t10.1177/1938965520971273\tThe Gender Wage Gap in Hospitality: New Evidence From Spain\tCalidad laboral\tBrecha salarial por genero; no es la misma variable que empleo adecuado.",
  "elasticidades_turismo\t10.1177/13548166261473021\tBeyond the multiplier: Cross-country variation in tourism employment elasticities\tTurismo y empleo\tVariacion internacional de elasticidades de empleo.",
  "casado2016\t10.1016/j.tourman.2015.06.015\tWage differences in the hospitality sector\tCalidad laboral\tComposicion educativa y ocupacional de las diferencias salariales.",
  "meta_turismo2026\t10.3390/businesses6010011\tThe Effect of Tourism on Employment: A Meta-Analysis and Meta-Regression of 39 Empirical Studies (2002–2023)\tTurismo y empleo\tHeterogeneidad por medida turistica, empleo y especificacion.",
  "genero_salarios2023\t10.2478/mmcks-2023-0024\tDoes the gender of hospitality employees affect the definition of wages in Spain?\tCalidad laboral\tGenero y salarios en hoteleria.",
  "grecia_regional\t10.35774/jee2025.03.486\tTourism-driven employment in Greece: Unpacking regional spillovers and the role of market dynamics\tTurismo y territorio\tEmpleo regional y encadenamientos territoriales.",
  "brecha_distribucion\t10.1177/13548166231181266\tThe gender wage gap across the wage distribution: Evidence in tourism at the sectoral level\tCalidad laboral\tHeterogeneidad de brechas salariales entre actividades.",
  "rimini_temporales\t10.1177/1354816620927524\tAssessing perceived job quality among seasonal tourism workers: The case of Rimini, Italy\tCalidad laboral\tEstacionalidad y calidad percibida del empleo turistico.",
  "linthon2024\t10.32479/ijefi.17162\tMicroeconomic Determinants of Underemployment and Unemployment in Ecuador 2019–2022\tMercado laboral Ecuador\tDeterminantes individuales del subempleo y desempleo con ENEMDU.",
  "pozo2026\t10.47550/RCE/36.1.6\tSegmentación del empleo en Ecuador con variables sociodemográficas: evidencia desde k- -prototypess\tMercado laboral Ecuador\tSegmentacion laboral y perfiles sociodemograficos.",
  "cuenca_alojamiento\t10.33324/uv.vi88.1164\tDinámicas de género y desigualdades sistémicas en el sector de alojamiento de Cuenca-Ecuador, 2024\tCalidad laboral\tCaso ecuatoriano de alojamiento y desigualdades de genero.",
  "peru_genero\t10.1016/j.annals.2025.104045\tTourism employment and evolving gender norms in Peru\tTurismo y territorio\tTurismo y normas de genero en comunidades peruanas.",
  "sudamerica_mujeres\t10.1108/IJCHM-04-2022-0449\tThe impact of tourism on the women employment in South American and Caribbean countries\tTurismo y empleo\tParticipacion laboral femenina en America Latina y Caribe.",
  "brasil_genero\t10.25145/j.pasos.2024.22.004\tMercado de trabalho e gênero. A participação das mulheres nas Atividades Características do Turismo\tCalidad laboral\tSegregacion ocupacional en actividades turisticas de Brasil.",
  "hernandez_genero\t10.14198/INTURI.25793\t¿Puede el turismo contribuir con la igualdad de género? Evidencia en países suramericanos\tTurismo y territorio\tTurismo e igualdad de genero a escala nacional sudamericana.",
  "cruceros_calidad\t10.1080/10941665.2020.1866625\tJob quality and work engagement in the cruise industry\tCalidad laboral\tCalidad y compromiso laboral en cruceros; antecedente localizado en bibliografia.",
  "mendez2026\t10.14198/INTURI.30790\tGender Equality in Tourism Employment in Europe: A Quantitative Analysis of Employment, Contract types, Wages and Leadership Gaps from an SDG Perspective\tCalidad laboral\tDiferencias de genero por dimensiones laborales.",
  "calidad_desempaquetada\t10.1177/0160449X251393445\tJob Quality Unpacked: Dimensions and Determinants\tCalidad laboral\tMarco conceptual multidimensional de la calidad laboral.",
  "bakas2018\t10.3727/109830418x15180180585167\tA Critical Approach to the Gender Wage Gap in Tourism Labor\tCalidad laboral\tAntecedente bibliografico sobre brechas de genero; revisar texto.",
  "campos2019\t10.1108/IJCHM-10-2017-0675\tThe employment multiplier in the European hospitality industry: a gender approach\tTurismo y empleo\tMultiplicadores laborales por genero; antecedente bibliografico.",
  "mooney2020\t10.1108/ijchm-09-2019-0780\tGender research in hospitality and tourism management: time to change the guard\tCalidad laboral\tPerspectiva de genero en investigacion turistica; antecedente bibliografico.",
  "nassani2019\t10.1016/j.jpolmod.2018.12.001\tThe impact of tourism and finance on women empowerment\tTurismo y territorio\tTurismo y empoderamiento femenino; antecedente bibliografico.",
  "oliver_sard\t10.1177/1096348020909423\tGender wage gap in hospitality\tCalidad laboral\tBrecha salarial en hoteleria; antecedente bibliografico.",
  "pena2020\t10.3390/su12135480\tTourism and the SDGs: An Analysis of Economic Growth, Decent Employment, and Gender Equality in the European Union (2009–2018)\tTurismo y empleo\tTurismo, ODS 8 e igualdad de genero; antecedente bibliografico.",
  "mackinnon_guia\t10.1016/j.jeconom.2022.04.001\tCluster-robust inference: A guide to empirical practice\tMetodologia\tInferencia con pocos grupos y diferencias de tamanos.",
  "mackinnon_logit\t10.1080/07474938.2025.2515161\tCluster-robust jackknife and bootstrap inference for logistic regression models\tMetodologia\tJustificacion del jackknife provincial en modelos Logit.",
  "cameron2015\t10.3368/jhr.50.2.317\tA Practitioner's Guide to Cluster-Robust Inference\tMetodologia\tCorrelacion intragrupo y errores agrupados.",
  "mackinnon_jack\t10.1002/jae.2969\tFast and reliable jackknife and bootstrap methods for cluster-robust inference\tMetodologia\tMetodos jackknife y sensibilidad a conglomerados influyentes."
), collapse="\n")

nuevos <- read.delim(text=texto, sep="\t", quote="", stringsAsFactors=FALSE,
                     check.names=FALSE, encoding="UTF-8")
stopifnot(nrow(nuevos)==39, sum(nuevos$eje!="Metodologia")==35,
          !anyDuplicated(tolower(nuevos$doi)),
          !anyDuplicated(c(prev$clave,nuevos$clave)),
          !any(tolower(nuevos$doi) %in% tolower(na.omit(prev$doi))))
nuevos$url <- paste0("https://doi.org/", nuevos$doi)
write.csv(nuevos,"documentacion/candidatos_nuevos_13c.csv",row.names=FALSE,fileEncoding="UTF-8")

# 2. Metadatos de Crossref (opcional, requiere internet, no instala paquetes).
# En caso de falta de conexion se conservan candidatos y se informa el estado.
consultar_internet <- TRUE
puede_consultar <- consultar_internet && requireNamespace("curl",quietly=TRUE) &&
  requireNamespace("jsonlite",quietly=TRUE)
# No se confunde metadato de Crossref con evaluacion de calidad ni lectura integral.
normalizar <- function(x) {
  x <- stringi::stri_trans_general(tolower(x),"Latin-ASCII")
  gsub("[^a-z0-9]","",x)
}
primero <- function(x) {
  if(is.null(x) || length(x)==0) return(NA_character_)
  as.character(x[[1]])
}
anio_de <- function(x) {
  if(is.null(x) || is.null(x[["date-parts"]])) return(NA_integer_)
  as.integer(x[["date-parts"]][[1]][[1]])
}
metadata <- function(i) {
  a <- nuevos[i,]
  archivo <- file.path("documentacion/cache_crossref",paste0(a$clave,".json"))
  out <- data.frame(clave=a$clave, titulo_registro=NA_character_, autores=NA_character_,
    anio=NA_integer_, anio_online=NA_integer_, anio_impreso=NA_integer_,
    revista=NA_character_, volumen=NA_character_, numero=NA_character_, paginas=NA_character_,
    tipo_registro=NA_character_, similitud_titulo=NA_real_, estado="Pendiente",
    detalle="", stringsAsFactors=FALSE)
  tryCatch({
    if(!requireNamespace("jsonlite",quietly=TRUE)) stop("jsonlite no disponible")
    if(file.exists(archivo)) {
      raw <- paste(readLines(archivo,warn=FALSE,encoding="UTF-8"),collapse="\n")
    } else {
      if(!puede_consultar) stop("Consulta desactivada o paquetes no disponibles")
      url <- paste0("https://api.crossref.org/works/",URLencode(a$doi,reserved=TRUE))
      h <- curl::new_handle(timeout=12,connecttimeout=5,
                            useragent="TurismoEmpleoEcuador-bibliografia/1.0")
      resp <- curl::curl_fetch_memory(url,handle=h)
      if(resp$status_code!=200) stop(paste("HTTP",resp$status_code))
      raw <- rawToChar(resp$content)
      # Guardar solo una respuesta JSON valida con DOI coincidente.
      check <- jsonlite::fromJSON(raw,simplifyVector=FALSE)$message
      stopifnot(identical(tolower(primero(check$DOI)),tolower(a$doi)))
      writeLines(enc2utf8(raw),archivo,useBytes=TRUE)
      Sys.sleep(.2)
    }
    m <- jsonlite::fromJSON(raw,simplifyVector=FALSE)$message
    stopifnot(identical(tolower(primero(m$DOI)),tolower(a$doi)))
    out$titulo_registro <- primero(m$title)
    if(length(m$author)) out$autores <- paste(vapply(m$author,function(z){
      if(!is.null(z$family)) paste(z$family,if(is.null(z$given)) "" else z$given,sep=", ")
      else if(!is.null(z$name)) z$name else ""
    },character(1)),collapse=" and ")
    out$anio_online <- anio_de(m$`published-online`)
    out$anio_impreso <- anio_de(m$`published-print`)
    out$anio <- anio_de(m$published)
    if(!is.na(out$anio_impreso)) out$anio <- out$anio_impreso
    if(is.na(out$anio)) out$anio <- anio_de(m$issued)
    out$revista <- primero(m$`container-title`)
    out$volumen <- primero(m$volume); out$numero <- primero(m$issue)
    out$paginas <- primero(m$page); out$tipo_registro <- primero(m$type)
    t1 <- normalizar(a$titulo_candidato); t2 <- normalizar(out$titulo_registro)
    if(!is.na(t2) && nzchar(t2)) out$similitud_titulo <-
      1-as.numeric(adist(t1,t2))/max(nchar(t1),nchar(t2))
    campos <- c(out$autores,out$titulo_registro,out$revista,as.character(out$anio))
    valido <- !anyNA(campos) && all(nzchar(campos)) &&
      isTRUE(out$tipo_registro=="journal-article") &&
      isTRUE(out$similitud_titulo>=.80)
    out$estado <- if(valido) "Metadatos DOI concordantes" else "Revisar metadatos"
    out$detalle <- "Confirmar ficha editorial, idioma, anio de volumen y contenido antes de citar."
    out
  },error=function(e){out$detalle <- conditionMessage(e);out})
}
# Si falla la primera consulta, evitar muchas esperas consecutivas sin conexion.
metas <- vector("list",nrow(nuevos)); fallos <- 0L
for(i in seq_len(nrow(nuevos))) {
  cat(sprintf("%02d/%02d %s\n",i,nrow(nuevos),nuevos$clave[i]))
  metas[[i]] <- metadata(i)
  if(metas[[i]]$estado=="Pendiente") fallos <- fallos+1L else fallos <- 0L
  if(fallos>=3L && puede_consultar) {
    puede_consultar <- FALSE
    cat("Tres fallos consecutivos: se detienen las consultas nuevas; se usa cache disponible.\n")
  }
}
metas <- do.call(rbind,metas)
stopifnot(identical(metas$clave,nuevos$clave))
nuevos <- cbind(nuevos,metas[setdiff(names(metas),"clave")])
nuevos$texto_completo_revisado <- "No"
nuevos$afirmacion_validada <- "Pendiente"
write.csv(nuevos,"documentacion/metadatos_nuevos_13c.csv",row.names=FALSE,fileEncoding="UTF-8",na="")

# 3. Matriz unificada. Mantener separadas las fuentes metodologicas.
# Conservar campos previos; no declarar verificacion integral.
prev$eje <- "Tematico previo (clasificar en lectura)"
prev$origen_13c <- "13B"
prev$estado_metadatos_13c <- "No reconsultado en 13C"
add <- data.frame(clave=nuevos$clave, autores=nuevos$autores, anio=nuevos$anio,
  titulo=ifelse(is.na(nuevos$titulo_registro),nuevos$titulo_candidato,nuevos$titulo_registro),
  tipo="article", publicacion=nuevos$revista, doi=nuevos$doi, url=nuevos$url,
  aporte=nuevos$uso_propuesto, limite="Pendiente de contraste con texto completo y poblacion estudiada",
  volumen=nuevos$volumen, numero=nuevos$numero, paginas=nuevos$paginas,
  estado="Candidata; no verificada integralmente", origen="Complementaria",
  texto_completo_revisado="No", afirmacion_validada="Pendiente", pagina_o_seccion="",
  decision="Pendiente de lectura y evaluacion de pertinencia", eje=nuevos$eje,
  origen_13c="13C", estado_metadatos_13c=nuevos$estado, stringsAsFactors=FALSE)
cols <- union(names(prev),names(add))
completar <- function(d){for(k in setdiff(cols,names(d))) d[[k]]<-NA;d[cols]}
matriz <- rbind(completar(prev),completar(add))
stopifnot(nrow(matriz)==60, !anyDuplicated(matriz$clave),
          !anyDuplicated(tolower(na.omit(matriz$doi))))
write.csv(matriz,"documentacion/matriz_candidatas_13c.csv",row.names=FALSE,fileEncoding="UTF-8",na="")

# 4. BibTeX preliminar solo para candidatos con metadatos suficientes.
# Se deja el BibTeX de 13B separado; NO reemplaza references.bib.
limpiar <- function(x) if(is.na(x)) "" else as.character(x)
ok <- nuevos[nuevos$estado=="Metadatos DOI concordantes",,drop=FALSE]
entradas <- vapply(seq_len(nrow(ok)),function(i){
  a <- ok[i,]
  campos <- c(author=a$autores,title=paste0("{",a$titulo_registro,"}"),
              year=a$anio,journal=a$revista,volume=a$volumen,number=a$numero,
              pages=a$paginas,doi=a$doi,url=a$url)
  campos <- vapply(campos,limpiar,character(1)); campos <- campos[nzchar(campos)]
  paste0("@article{",a$clave,",\n  ",paste(paste0(names(campos)," = {",campos,"}"),collapse=",\n  "),"\n}")
},character(1))
writeLines(enc2utf8(c("% Bibliografia preliminar: revisar antes de citar.",entradas)),
           "documentacion/referencias_candidatas_13c.bib",useBytes=TRUE)

# 5. Inventario de avance. El numero 50 es un objetivo de candidatos, no de lecturas.
resumen <- data.frame(publicaciones_candidatas=nrow(matriz),
  articulos_tematicos_candidatos=sum(matriz$tipo=="article" & matriz$eje!="Metodologia"),
  articulos_metodologicos_candidatos=sum(matriz$tipo=="article" & matriz$eje=="Metodologia"),
  otras_publicaciones=sum(matriz$tipo!="article"),
  nuevos_metadatos_concordantes=sum(nuevos$estado=="Metadatos DOI concordantes"),
  nuevos_metadatos_pendientes=sum(nuevos$estado!="Metadatos DOI concordantes"),
  lecturas_integrales_confirmadas=sum(matriz$texto_completo_revisado=="Si",na.rm=TRUE))
write.csv(resumen,"resultados/auditoria/resumen_bibliografico_13c.csv",row.names=FALSE)
writeLines(c("# Ampliacion bibliografica 13C", "",
  "Se agregan 35 candidatos tematicos y 4 metodologicos a las 21 publicaciones previas.",
  "El registro de DOI y el tipo journal-article no prueban arbitraje, calidad ni pertinencia.",
  "Se deben leer los textos completos, documentar resultados y contrastar las afirmaciones.",
  "Algunos candidatos fueron identificados en bibliografias de otros articulos.",
  "No se presenta este inventario como revision sistematica.",
  "Los articulos metodologicos no cuentan en el objetivo tematico de 50.",
  "Revisar fechas de publicacion en linea y en volumen, y actualizar fecha del informe si procede.",
  "El BibTeX original y los capitulos se mantienen intactos."),"documentacion/protocolo_13c.md")
print(resumen,row.names=FALSE)
print(nuevos[c("clave","doi","anio","estado")],row.names=FALSE)
cat("\nSCRIPT 13C: AMPLIACION DE CANDIDATOS COMPLETADA\n")
cat("NO EQUIVALE A 50 ARTICULOS LEIDOS O VERIFICADOS INTEGRALMENTE\n")
cat("CAPITULOS Y BASES ORIGINALES SIN MODIFICACIONES\n")
