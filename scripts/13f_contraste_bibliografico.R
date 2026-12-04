# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 13F: AMPLIACION DE EVIDENCIA Y BORRADORES
# Ejecutar desde la raiz del proyecto. No instala paquetes ni reestima modelos.
stopifnot(file.exists('_quarto.yml'))
leer <- function(p) {
  stopifnot(file.exists(p), file.info(p)$size > 0)
  read.csv(p, stringsAsFactors=FALSE, fileEncoding='UTF-8', na.strings='')
}
matriz <- leer('documentacion/matriz_revision_13e.csv')
prev <- leer('documentacion/evidencia_13e.csv')
stopifnot(nrow(matriz)==60, nrow(prev)==19, !anyDuplicated(matriz$clave))
# Evidencia consultada: resumen o secciones publicas, no lectura integral.
filas <- list(
  c("reinoso2025",
    "https://dominiodelasciencias.com/ojs/index.php/es/article/view/4327",
    "El resumen editorial no especifica muestra ni estimador.",
    "El resumen describe la transformacion de las formas de trabajo vinculada a la expansion del turismo.",
    "Solo contexto conceptual; no se comprueban estimaciones empiricas ni causalidad.",
    "Resumen"),
  c("wang2024",
    "https://research.polyu.edu.hk/en/publications/decent-work-in-tourism-and-hospitality-a-systematic-literature-re/",
    "Revision sistematica de 41 articulos y mapeo tematico.",
    "Identifica seis grupos tematicos, incluidos derechos laborales, genero, salud y calidad del empleo.",
    "Revision internacional; no estima empleo adecuado en Ecuador.",
    "Resumen institucional"),
  c("lopez2024",
    "https://aulavirtual.web.ve/revista/ojs/index.php/aulavirtual/article/view/286",
    "Analisis multivariado y comparacion de medias de visitantes, ventas e impuestos.",
    "Reporta expansion turistica especialmente en Pichincha, Guayas, Azuay y Galapagos, con caida durante la pandemia.",
    "No estima empleo adecuado; verificar periodo efectivo, pues el texto y el titulo no coinciden plenamente.",
    "Resumen"),
  c("burbano2021",
    "https://redi.cedia.edu.ec/document/170950",
    "Metodos mixtos con agricultores y pescadores de las tres islas mas pobladas.",
    "Identifica atractivo del turismo y diferencias en barreras y oportunidades de diversificacion de medios de vida.",
    "Estudio insular de medios de vida, no una estimacion de empleo adecuado. Texto completo no accesible en esta consulta.",
    "Resumen reproducido por REDI"),
  c("roque2026",
    "https://www.cienciayeducacion.com/index.php/journal/article/view/zenodo.21865345",
    "Modelo longitudinal con PIB real como dependiente, indicadores turisticos 2016-2025.",
    "Reporta relacion estadistica de la actividad turistica con PIB real; destaca ingresos y empleo del sector.",
    "Pocas observaciones temporales; PIB real no equivale a empleo adecuado individual.",
    "Resumen"),
  c("quintero2025",
    "https://revistas.urosario.edu.co/index.php/economia/article/view/15059",
    "Logit ordenado generalizado con ENEMDU 2019, 2021 y 2022; calidad por ingreso, estabilidad y prestaciones.",
    "Reporta precarizacion laboral, especialmente en jovenes, personas de baja escolaridad y minorias etnicas.",
    "Indice multidimensional y periodo distintos; no estudia intensidad turistica. Cita editorial 2025, volumen 2024.",
    "Resumen"),
  c("vera2026",
    "https://polodelconocimiento.com/ojs/index.php/es/rt/printerFriendly/12080/html",
    "Analisis descriptivo de composicion del empleo adecuado, diciembre 2007 a mayo 2026.",
    "Reporta mayor participacion femenina, menor presencia juvenil y mayor presencia de asalariados y trabajadores con educacion media y superior.",
    "Cambios de composicion entre quienes tienen empleo adecuado no equivalen a cambios en probabilidades individuales.",
    "Resumen y resultados descriptivos"),
  c("aucancela2025",
    "https://polodelconocimiento.com/ojs/index.php/es/article/view/10663/0",
    "Panel de provincias amazonicas, 2014-2024, con fuentes oficiales y estimaciones de turismo comunitario.",
    "Reporta asociaciones positivas con PIB y negativas con desempleo y pobreza.",
    "Revisar medicion de turistas y especificacion del panel; no identificar causalidad ni empleo adecuado.",
    "Resumen"),
  c("castro2024",
    "https://revistaveritas.org/index.php/veritas/article/view/168",
    "Revision documental cualitativa sobre Quevedo, 2000-2022.",
    "Describe diversificacion de atractivos, ampliacion de infraestructura y oportunidades economicas y laborales.",
    "Caso local descriptivo; no ofrece una estimacion comparable con el Logit.",
    "Resumen"),
  c("alcivar2020",
    "https://revistas.uis.edu.co/index.php/revistasaluduis/article/view/10144",
    "Estudio descriptivo transversal de percepcion de seguridad y salud con ENEMDU junio 2018.",
    "Reporta carencias de examenes ocupacionales, informacion y capacitacion sobre riesgos.",
    "Seguridad y salud no son equivalentes a empleo adecuado; datos de 2018. Acceso al portal completo fallido en esta consulta.",
    "Resumen indexado"),
  c("choy1995",
    "https://www.sciencedirect.com/science/article/abs/pii/0261517794000234",
    "Estudio de calidad del empleo turistico en Hawai.",
    "Reporta heterogeneidad salarial y elevada satisfaccion en los empleos turisticos estudiados.",
    "Caso y periodo distintos; no generalizar a Ecuador. Solo resumen indexado disponible.",
    "Resumen indexado"),
  c("alpes_empleo",
    "https://ideas.repec.org/a/taf/reroxx/v36y2023i1p2080737.html",
    "Series temporales 2000-2019 de Eslovenia, VAR y pruebas de Granger.",
    "Reporta relaciones predictivas bidireccionales entre llegadas y empleo de alojamiento.",
    "Granger no identifica por si sola causalidad estructural; no mide empleo adecuado.",
    "Resumen"),
  c("atraccion_hotel",
    "https://www.sciencedirect.com/science/article/pii/S0261517724000074",
    "Analisis de vacantes, salarios hoteleros y rotacion voluntaria en Estados Unidos.",
    "Reporta relaciones positivas de vacantes y salarios de hoteleria con rotacion voluntaria en otros sectores.",
    "Rotacion laboral no equivale a calidad del empleo; no trasladar magnitudes a Ecuador. Solo resumen indexado.",
    "Resumen indexado")
)
nuevas <- as.data.frame(do.call(rbind,filas),stringsAsFactors=FALSE)
names(nuevas) <- c('clave','fuente','metodo','hallazgo','limite','seccion')
nuevas$alcance <- ifelse(nuevas$seccion=='Resumen indexado',
  'Extracto del resumen indexado; no lectura integral',
  'Resumen o secciones seleccionadas; no lectura integral')
nuevas$fecha_revision <- '2026-12-01'
stopifnot(nrow(nuevas)==13, all(nuevas$clave %in% matriz$clave),
          !anyDuplicated(c(prev$clave,nuevas$clave)))
evidencia <- rbind(prev,nuevas[names(prev)])
for(i in seq_len(nrow(nuevas))) {
  j <- match(nuevas$clave[i],matriz$clave)
  matriz$metodo[j] <- nuevas$metodo[i]
  matriz$aporte[j] <- nuevas$hallazgo[i]
  matriz$limite[j] <- nuevas$limite[i]
  matriz$revision_contenido[j] <- nuevas$alcance[i]
  matriz$fuente_evidencia[j] <- nuevas$fuente[i]
  matriz$fecha_revision_contenido[j] <- nuevas$fecha_revision[i]
  matriz$pagina_o_seccion[j] <- nuevas$seccion[i]
  matriz$afirmacion_validada[j] <- 'Contraste parcial de contenido'
  if(nuevas$clave[i]=='reinoso2025')
    matriz$afirmacion_validada[j] <- 'Contexto conceptual; estimaciones no verificadas'
  matriz$decision[j] <- 'Uso provisional limitado a evidencia consultada'
}
# No modificar la columna de lecturas integrales ni sobreescribir 13E.
write.csv(evidencia,'documentacion/evidencia_13f.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
write.csv(matriz,'documentacion/matriz_revision_13f.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
pendientes <- matriz[!matriz$clave %in% evidencia$clave,]
write.csv(pendientes,'documentacion/pendientes_revision_13f.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
# Generar bibliografia provisional para los 32 antecedentes.
sel <- matriz[match(evidencia$clave,matriz$clave),]
stopifnot(all(sel$tipo=='article'),!anyNA(sel[c('autores','anio','titulo','publicacion')]))
limpiar <- function(x) if(is.na(x)) '' else as.character(x)
entradas <- vapply(seq_len(nrow(sel)),function(i){
  a <- sel[i,]
  campos <- c(author=a$autores,title=paste0('{',a$titulo,'}'),year=a$anio,
              journal=a$publicacion,volume=a$volumen,number=a$numero,pages=a$paginas,
              doi=a$doi,url=a$url)
  campos <- vapply(campos,limpiar,character(1))
  campos <- campos[nzchar(campos)]
  paste0('@article{',a$clave,',\n  ',paste(paste0(names(campos),' = {',campos,'}'),collapse=',\n  '),'\n}')
},character(1))
carpeta <- 'documentacion/borradores'
escribir <- function(x,nombre) writeLines(enc2utf8(x),file.path(carpeta,nombre),useBytes=TRUE)
escribir(c('% Bibliografia provisional: contraste parcial de 32 fuentes.',entradas),'referencias_13f.bib')
# Ampliar los borradores existentes sin alterar originales.
abrir <- function(nombre) {
  x <- readLines(file.path(carpeta,nombre),encoding='UTF-8',warn=FALSE)
  x <- sub('referencias_13e.bib','referencias_13f.bib',x,fixed=TRUE)
  x <- gsub(' — borrador de revisión',' — borrador ampliado',x,fixed=TRUE)
  k <- which(x=='::: {.callout-note}')
  if(length(k)) x <- x[seq_len(k[1]-1)]
  x
}
insertar <- function(x,antes,texto) {
  k <- match(antes,x); stopifnot(!is.na(k))
  append(x,c(texto,''),after=k-1L)
}
marco <- abrir('marco_teorico_13e.qmd')
disc <- abrir('discusion_13e.qmd')
marco <- insertar(marco,"# Calidad del empleo y heterogeneidad sectorial",c(
  "En Ecuador, @reinoso2025 contextualiza la transformación del trabajo vinculada al turismo, aunque el resumen consultado no permite verificar una estimación empírica. @lopez2024 describe la expansión de la actividad turística en Pichincha, Guayas, Azuay y Galápagos. Por su parte, @roque2026 relaciona indicadores turísticos con el PIB real y reconoce la limitación de su serie temporal.",
  "",
  "Los estudios territoriales también muestran diferencias de contexto. @burbano2021 examina las oportunidades y barreras de diversificación de los medios de vida en Galápagos; @aucancela2025 estudia el turismo comunitario amazónico y sus asociaciones con PIB, desempleo y pobreza; @castro2024 describe el desarrollo turístico local de Quevedo. Sus resultados no son estimaciones de la probabilidad individual de empleo adecuado.",
  "",
  "En Eslovenia, @alpes_empleo examina relaciones temporales entre llegadas de turistas y empleo de alojamiento. El diseño de series temporales difiere del corte transversal provincial utilizado aquí."))
marco <- insertar(marco,"# Factores individuales y diferencias territoriales",c(
  "La revisión sistemática de @wang2024 organiza el trabajo decente en turismo y hotelería en seis ámbitos, incluyendo derechos laborales, género, salud y calidad del empleo. @choy1995 ilustra que las remuneraciones y la satisfacción laboral no tienen por qué evolucionar de la misma manera. @alcivar2020 documenta carencias en prevención de riesgos laborales en Ecuador, una dimensión no observada en nuestra definición binaria.",
  "",
  "En el sector hotelero estadounidense, @atraccion_hotel encuentra relaciones entre salarios, vacantes y rotación voluntaria en otras industrias. Esta evidencia se refiere a movilidad laboral, no a empleo adecuado, y su extrapolación a Ecuador requiere cautela."))
marco <- insertar(marco,"# Brecha de investigación y planteamiento",c(
  "El análisis de @quintero2025 identifica un deterioro de la calidad del empleo tras la pandemia con especial incidencia en jóvenes y trabajadores de menor escolaridad. @vera2026 estudia cambios en la composición de la población con empleo adecuado en Ecuador. Estos antecedentes justifican considerar la heterogeneidad individual sin asumir que las características observadas causan las diferencias de empleo."))
disc <- insertar(disc,"# Heterogeneidad de la oferta turística",c(
  "Los antecedentes nacionales sobre expansión del turismo [@lopez2024; @roque2026] aportan contexto económico, pero miden actividad sectorial y PIB, no nuestra variable dependiente. La relación temporal entre llegadas y empleo en Eslovenia [@alpes_empleo] tampoco equivale al coeficiente transversal ecuatoriano."))
disc <- insertar(disc,"# Alcance de los hallazgos e implicaciones",c(
  "La alta intensidad registrada de Galápagos debe distinguirse de su influencia en el modelo ajustado. @burbano2021 documenta que la transición hacia actividades turísticas depende de oportunidades y barreras locales. Los antecedentes amazónicos y de Quevedo [@aucancela2025; @castro2024] refuerzan la conveniencia de considerar el contexto territorial, sin explicar por sí mismos la influencia de Pichincha.",
  "",
  "Las diferencias laborales por edad y educación son compatibles con la heterogeneidad estudiada por @quintero2025 y @vera2026. Las dimensiones de seguridad, derechos y satisfacción examinadas por @alcivar2020, @wang2024 y @choy1995 muestran el alcance limitado del empleo adecuado como aproximación a calidad laboral. La movilidad entre sectores descrita por @atraccion_hotel es una posible línea de análisis futuro, no un mecanismo comprobado en este estudio."))
nota <- c('','::: {.callout-note}',
  'Borrador provisional: 32 antecedentes con contraste parcial de contenido. Quedan 18 artículos temáticos pendientes de contraste y no se acredita lectura integral de los 50.',':::')
marco <- c(marco,nota); disc <- c(disc,nota)
claves <- unique(unlist(regmatches(c(marco,disc),gregexpr('@[[:alnum:]_]+',c(marco,disc)))))
stopifnot(all(sub('^@','',claves) %in% sel$clave))
escribir(marco,'marco_teorico_13f.qmd')
escribir(disc,'discusion_13f.qmd')
resumen <- data.frame(publicaciones=nrow(matriz),
  tematicos=sum(matriz$tipo=='article' & matriz$eje!='Metodologia'),
  contrastados=nrow(evidencia),
  tematicos_pendientes=sum(matriz$tipo=='article' & matriz$eje!='Metodologia' & !matriz$clave %in% evidencia$clave),
  lecturas_integrales=sum(matriz$texto_completo_revisado=='Si',na.rm=TRUE))
write.csv(resumen,'resultados/auditoria/resumen_bibliografico_13f.csv',row.names=FALSE)
print(resumen,row.names=FALSE)
cat('\nSCRIPT 13F COMPLETADO: CONTRASTE PARCIAL\n')
cat('CAPITULOS ORIGINALES Y BASES SIN MODIFICACIONES\n')
