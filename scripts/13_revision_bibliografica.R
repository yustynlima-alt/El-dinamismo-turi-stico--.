# SCRIPT 13: INVENTARIO Y REVISION BIBLIOGRAFICA INICIAL
# Ejecutar desde la raiz del proyecto. No instala paquetes ni altera capitulos.
library(stringr)
stopifnot(file.exists('_quarto.yml'))
for (p in c('documentacion','resultados/auditoria'))
  dir.create(p,recursive=TRUE,showWarnings=FALSE)

# 1. Inventario de citas originales (no equivale a estudios verificados).
archivos <- unique(c(list.files('.',pattern='\\.qmd$',full.names=TRUE),
                     list.files('capitulos',pattern='\\.qmd$',recursive=TRUE,full.names=TRUE)))
stopifnot(length(archivos)>0)
pat_anio <- '\\b(?:19|20)[0-9]{2}[a-z]?\\b'
pat_clave <- '(?<![[:alnum:]_.])@([[:alnum:]_][[:alnum:]_.:/-]*)'
pat_doi <- '10\\.[0-9]{4,9}/[^[:space:]<>"}\\]]+'
inventario <- do.call(rbind,lapply(archivos,function(p){
  x <- readLines(p,warn=FALSE,encoding='UTF-8')
  k <- which(str_detect(x,pat_anio)|str_detect(x,pat_clave)|str_detect(x,pat_doi))
  data.frame(archivo=rep(p,length(k)),linea=k,texto=x[k],
    anios=vapply(str_extract_all(x[k],pat_anio),paste,collapse='; ',FUN.VALUE=character(1)),
    claves=vapply(str_extract_all(x[k],pat_clave),paste,collapse='; ',FUN.VALUE=character(1)),
    doi_detectado=vapply(str_extract_all(x[k],pat_doi),paste,collapse='; ',FUN.VALUE=character(1)),
    stringsAsFactors=FALSE)
}))
write.csv(inventario,'resultados/auditoria/citas_originales_13.csv',row.names=FALSE,fileEncoding='UTF-8')

# 2. Revisar claves de la bibliografia actual. Deteccion preliminar por expresiones regulares.
bibfiles <- unique(c(list.files('.',pattern='\\.bib$',full.names=TRUE),
                      list.files('capitulos',pattern='\\.bib$',recursive=TRUE,full.names=TRUE)))
pat_bib <- '(?i)@[a-z]+\\s*[{(]\\s*([^,[:space:]]+)\\s*,'
claves_bib <- if(length(bibfiles)) do.call(rbind,lapply(bibfiles,function(p){
  t <- paste(readLines(p,warn=FALSE,encoding='UTF-8'),collapse='\n')
  z <- str_match_all(t,pat_bib)[[1]][,2]
  data.frame(archivo=rep(p,length(z)),clave=z,stringsAsFactors=FALSE)
})) else data.frame(archivo=character(),clave=character())
write.csv(claves_bib,'resultados/auditoria/claves_bib_originales_13.csv',row.names=FALSE,fileEncoding='UTF-8')
z <- unique(unlist(lapply(archivos,function(p){
  x <- paste(readLines(p,warn=FALSE,encoding='UTF-8'),collapse='\n')
  str_match_all(x,pat_clave)[[1]][,2]
})))
z <- sub('[.:]+$','',z)
z <- z[!grepl('^(fig|tbl|sec|eq|lst|thm|lem|nte|exm|exr|prp|cor|cnj|def|alg|tip|wrn|imp|cau)-',z)]
claves <- data.frame(clave=z,en_bibliografia=z %in% claves_bib$clave)
write.csv(claves,'resultados/auditoria/correspondencia_claves_13.csv',row.names=FALSE,fileEncoding='UTF-8')

# 3. Publicaciones localizadas en sus portales editoriales o institucionales.
# Se verifica existencia, metadatos y pertinencia preliminar por resumen.
# NO se declara lectura integral ni se cuentan informes como articulos.
fuentes <- data.frame(
 clave=c('reinoso2025','quintana2024','gordillo2023','wang2024','melian2025','bocarejo2026'),
 autores=c('Reinoso Haro, Alexis Gabriel and García León, Johana Guadalupe and Quintana Saltos, María Fernanda and del Salto Dávila, Doly Silvana',
 'Quintana Puga, Danilo Paul and Cali Pereira, Margoth Isabel and Garrido Patrel, Andrea Margarita',
 'Gordillo, Estefany Alejandra and Longart, Pedro','Wang, Danni and Cheung, Catherine','Melián González, Santiago',
 'Bocarejo, Diana and García-Suaza, Andrés and Rodríguez Acosta, Mauricio Andrés and Sarango, Alexander and Vásquez, Mateo'),
 anio=c(2025,2024,2023,2024,2025,2026),
 titulo=c('Turismo y Empleo en Ecuador: Una Evaluación del Impacto en el Mercado Laboral',
 'El Empleo en el Sector Turismo del Ecuador Post Pandemia de Covid-19',
 "Pursuing the Agenda 2030? A critical discourse analysis of decent work and economic growth in Ecuador's tourism policy",
 'Decent work in tourism and hospitality – a systematic literature review, classification, and research recommendations',
 'Job quality in the tourism industry','Desafíos y oportunidades para la inclusión laboral de las mujeres en el sector turístico de Ecuador'),
 revista=c('Dominio de las Ciencias','Dominio de las Ciencias','International Journal of Tourism Policy',
 'International Journal of Contemporary Hospitality Management','PASOS Revista de Turismo y Patrimonio Cultural',''),
 volumen=c('11','10','13','36','23',''), numero=c('2','3','4','7','1',''),
 paginas=c('209--233','481--495','331--347','2194--2213','25--40',''),
 tipo=c(rep('article',5),'techreport'),
 doi=c('10.23857/dc.v11i2.4327','10.23857/dc.v10i3.3935','10.1504/IJTP.2023.132227',
 '10.1108/IJCHM-10-2022-1263','10.25145/j.pasos.2025.23.002','10.18235/0013963'),
 url_editorial=c('https://www.dominiodelasciencias.com/ojs/index.php/es/article/view/4327',
 'https://dominiodelasciencias.com/ojs/index.php/es/article/view/3935',
 'https://www.inderscience.com/info/e_inarticle.php?artid=132227',
 'https://research.polyu.edu.hk/en/publications/decent-work-in-tourism-and-hospitality-a-systematic-literature-re/',
 'https://ojsull.webs.ull.es/ojs/index.php/Revista/en/article/view/4006',
 'https://publications.iadb.org/es/desafios-y-oportunidades-para-la-inclusion-laboral-de-las-mujeres-en-el-sector-turistico-de-ecuador'),
 metodo=c('No detallado en resumen; revisar texto completo','Cuantitativo, empleo turistico 2021-2023',
 'Analisis critico del discurso de politicas','Revision sistematica de 41 estudios y mapeo bibliografico',
 'Analisis de datos europeos y bases de condiciones de trabajo','Metodos cuantitativos y cualitativos, Sierra y Amazonia'),
 aporte=c('Contexto de transformaciones laborales vinculadas al turismo; sin atribuir estimaciones no comprobadas',
 'Recuperacion del volumen de empleo turistico; no mide empleo adecuado entre todos los ocupados',
 'Distingue crecimiento y trabajo decente en la politica turistica ecuatoriana',
 'Fundamenta el caracter multidimensional del trabajo decente',
 'Encuentra diferencias de calidad entre actividades turisticas; relevante para sensibilidad por alojamiento',
 'Documenta desigualdades laborales de genero en el sector turistico ecuatoriano'),
 limite=c('Revisar metodologia, resultados y calidad de referencias antes de usar cifras',
 'Periodo y variable dependiente diferentes a nuestro estudio','No estima nuestra asociacion individual',
 'Revision internacional; no estima nuestro coeficiente','Europa y medidas laborales distintas; no extrapolar magnitudes',
 'Informe del BID, no articulo de revista; ambito y poblacion diferentes'),
 estado='Metadatos y resumen contrastados; texto completo pendiente',
 fecha_revision='2026-12-01',stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(fuentes$clave),!anyDuplicated(tolower(fuentes$doi)))
write.csv(fuentes,'documentacion/fuentes_preverificadas_13.csv',row.names=FALSE,fileEncoding='UTF-8')

# 4. BibTeX separado: no reemplazar references.bib ni alterar citas existentes.
entradas <- vapply(seq_len(nrow(fuentes)),function(i){
  a <- fuentes[i,]
  campos <- c(author=a$autores,title=paste0('{',a$titulo,'}'),year=a$anio,
    journal=a$revista,volume=a$volumen,number=a$numero,pages=a$paginas,
    institution=if(a$tipo=='techreport') 'Banco Interamericano de Desarrollo' else '',doi=a$doi,
    url=paste0('https://doi.org/',a$doi))
  campos <- campos[nzchar(campos)]
  paste0('@',a$tipo,'{',a$clave,',\n  ',paste(paste0(names(campos),' = {',campos,'}'),collapse=',\n  '),'\n}')
},character(1))
writeLines(enc2utf8(entradas),'documentacion/referencias_preverificadas_13.bib',useBytes=TRUE)

# 5. Matriz para validar los estudios originales y nuevas fuentes, sin perder ediciones.
matriz_ruta <- 'documentacion/matriz_revision_bibliografica.csv'
if(!file.exists(matriz_ruta)){
  matriz <- data.frame(clave=fuentes$clave,autor=fuentes$autores,anio=fuentes$anio,
    titulo=fuentes$titulo,doi=fuentes$doi,url=fuentes$url_editorial,tipo=fuentes$tipo,
    metodo=fuentes$metodo,hallazgo=fuentes$aporte,limitaciones=fuentes$limite,
    afirmacion_del_marco='',pagina_o_seccion='',texto_completo_revisado='No',
    decision='Pendiente de lectura y contraste',stringsAsFactors=FALSE)
  write.csv(matriz,matriz_ruta,row.names=FALSE,fileEncoding='UTF-8')
}
writeLines(c('# Revision bibliografica inicial','',
 'Las coincidencias por anio o clave son candidatos, no un conteo de estudios.',
 'Verificar autor, titulo, fecha, DOI o enlace oficial, metodo, muestra, resultado y afirmacion respaldada.',
 'Un DOI no garantiza pertinencia ni calidad. Las publicaciones sin DOI pueden ser validas.',
 'Distinguir empleo turistico, empleo adecuado entre todos los ocupados y trabajo decente multidimensional.',
 'No presentar la busqueda inicial como revision sistematica ni declarar 50 estudios verificados.',
 'Los archivos originales QMD y BIB se conservan sin modificaciones.'),
 'documentacion/protocolo_revision_13.md')
cat('\nSCRIPT 13A: INVENTARIO BIBLIOGRAFICO COMPLETADO\n')
cat('Capitulos y archivos QMD revisados:',length(archivos),'\n')
cat('Lineas candidatas a citas:',nrow(inventario),'\n')
cat('Entradas BibTeX originales detectadas:',nrow(claves_bib),'\n')
cat('Claves de cita sin correspondencia preliminar:',sum(!claves$en_bibliografia),'\n')
cat('Publicaciones localizadas:',nrow(fuentes),'(5 articulos y 1 informe)\n')
cat('Verificacion integral de los 50 estudios: PENDIENTE\n')
print(fuentes[c('clave','anio','doi','estado')],row.names=FALSE)
cat('\n===== CITAS ORIGINALES PARA REVISION =====\n')
print(inventario[c('archivo','linea','texto')],row.names=FALSE,max=10000)
cat('\nARCHIVOS ORIGINALES SIN MODIFICACIONES\n')
