# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 13E: AMPLIACION DE EVIDENCIA Y BORRADORES
# Ejecutar desde la raiz del proyecto. No instala paquetes ni reestima modelos.
stopifnot(file.exists('_quarto.yml'))
leer <- function(p) {
  stopifnot(file.exists(p), file.info(p)$size > 0)
  read.csv(p, stringsAsFactors=FALSE, fileEncoding='UTF-8', na.strings='')
}
matriz <- leer('documentacion/matriz_revision_13d.csv')
prev <- leer('documentacion/evidencia_editorial_13d.csv')
stopifnot(nrow(matriz)==60, nrow(prev)==9, !anyDuplicated(matriz$clave))
# Evidencia consultada: resumen o secciones publicas, no lectura integral.
filas <- list(
  c('faber2019',
    'https://ideas.repec.org/a/aea/aecrev/v109y2019i6p2245-93.html',
    'Microdatos de Mexico, modelo de equilibrio espacial y estrategia empirica',
    'Reporta ganancias economicas locales y efectos indirectos en manufactura; los beneficios agregados no equivalen a los locales.',
    'No estima empleo adecuado individual en Ecuador.', 'Resumen'),
  c('ribeiro2024',
    'https://ideas.repec.org/a/bla/jregsc/v64y2024i5p1622-1646.html',
    'Panel dinamico de microrregiones de Brasil, 2006-2019',
    'Especializacion, urbanizacion y diversificacion se relacionan positivamente con empleo turistico a largo plazo.',
    'Empleo sectorial agregado, no calidad laboral individual.', 'Resumen'),
  c('meta_turismo2026', 'https://www.mdpi.com/2673-7116/6/1/11',
    'Metaanalisis de 401 correlaciones parciales de 39 estudios',
    'Asociacion positiva de magnitud modesta; depende del indicador, controles y especificacion. Detecta sesgo de publicacion.',
    'Sintetiza cantidad de empleo y no calidad; correlaciones no comparables directamente con AME.', 'Resumen y conclusiones'),
  c('linthon2024',
    'https://rise.ecotec.edu.ec/en/publications/microeconomic-determinants-of-underemployment-and-unemployment-in/',
    'Logit multinomial con ENEMDU 2019 y 2022',
    'Las probabilidades laborales varian con educacion, experiencia, genero y otras caracteristicas.',
    'Incluye desempleo; universo y periodo distintos del presente estudio.', 'Resumen'),
  c('genero_indice','https://portalcientifico.urjc.es/en/ipublic/item/9285312',
    'Indice compuesto de condiciones laborales en hoteleria',
    'Encuentra menor calidad laboral femenina y una brecha creciente con la edad.',
    'Indice y poblacion sectorial distintos de empleo adecuado ENEMDU.', 'Resumen'),
  c('sudamerica_mujeres',
    'https://www.emerald.com/ijchm/article-abstract/35/9/3095/161351/The-impact-of-tourism-on-the-women-employment-in',
    'Panel estatico y dinamico de 32 paises de Sudamerica y Caribe, 1996-2020',
    'Reporta mayor empleo femenino en servicios asociado al turismo y reduccion de oportunidades en agricultura e industria.',
    'Participacion y empleo sectorial agregados, no calidad laboral individual.', 'Resumen'),
  c('casado2016','https://ideas.repec.org/a/eee/touman/v52y2016icp96-109.html',
    'Descomposicion salarial en Espana, 2002-2010',
    'Gran parte de la desventaja salarial hotelera se relaciona con caracteristicas educativas y ocupacionales; los altamente cualificados son una excepcion.',
    'Estudia salarios y no empleo adecuado; otro mercado laboral.', 'Resumen'),
  c('rimini_temporales','https://cris.unibo.it/handle/11585/850727',
    '407 trabajadores estacionales de Rimini, 2013; indice y tecnicas estadisticas',
    'Documenta precariedad objetiva y percepciones laborales heterogeneas.',
    'Muestra estacional local; no generalizar a Ecuador.', 'Resumen'),
  c('subsectores_ingresos','https://ideas.repec.org/a/gam/jmathe/v9y2021i22p2844-d675774.html',
    'Panel de 24 paises OCDE, 2008-2018',
    'La composicion del empleo por actividad turistica se relaciona de modo diferenciado con ingresos por llegada.',
    'Ingresos turisticos por llegada no son salarios ni empleo adecuado.', 'Resumen'),
  c('trabajo_decente_hotel','https://www.mdpi.com/2071-1050/16/19/8428',
    'Discusion de condiciones de trabajo y agenda de trabajo decente',
    'Discute barreras laborales y propone salarios adecuados, seguridad, desarrollo profesional y representacion.',
    'Argumentacion conceptual y recomendaciones, no una estimacion de nuestra asociacion.', 'Secciones 4 y 5')
)
nuevas <- as.data.frame(do.call(rbind,filas),stringsAsFactors=FALSE)
names(nuevas) <- c('clave','fuente','metodo','hallazgo','limite','seccion')
nuevas$alcance <- 'Resumen o secciones seleccionadas; no lectura integral'
nuevas$fecha_revision <- '2026-12-01'
stopifnot(nrow(nuevas)==10, all(nuevas$clave %in% matriz$clave),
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
  matriz$decision[j] <- 'Uso provisional limitado a evidencia consultada'
}
# No modificar la columna de lecturas integrales ni sobreescribir 13D.
write.csv(evidencia,'documentacion/evidencia_13e.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
write.csv(matriz,'documentacion/matriz_revision_13e.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
pendientes <- matriz[!matriz$clave %in% evidencia$clave,]
write.csv(pendientes,'documentacion/pendientes_revision_13e.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
# Generar bibliografia provisional para los 19 antecedentes.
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
escribir(c('% Bibliografia provisional: contraste parcial de 19 fuentes.',entradas),'referencias_13e.bib')
# Ampliar los borradores existentes sin alterar originales.
abrir <- function(nombre) {
  x <- readLines(file.path(carpeta,nombre),encoding='UTF-8',warn=FALSE)
  x <- sub('referencias_13d.bib','referencias_13e.bib',x,fixed=TRUE)
  x <- gsub(' — borrador de revisión',' — borrador ampliado',x,fixed=TRUE)
  k <- which(x=='::: {.callout-note}')
  if(length(k)) x <- x[seq_len(k[1]-1)]
  x
}
insertar <- function(x,antes,texto) {
  k <- match(antes,x); stopifnot(!is.na(k))
  append(x,c(texto,''),after=k-1L)
}
marco <- abrir('marco_teorico_13d.qmd')
marco <- insertar(marco,'# Calidad del empleo y heterogeneidad sectorial',c(
  'El análisis territorial de @faber2019 muestra que los beneficios económicos locales del turismo pueden extenderse a otras actividades, sin que los resultados locales sean equivalentes a los nacionales. En Brasil, @ribeiro2024 vincula el empleo turístico de largo plazo con especialización, densidad poblacional y diversificación.',
  '',
  'El metaanálisis de @meta_turismo2026 identifica una asociación positiva modesta con la cantidad de empleo y heterogeneidad según las mediciones y métodos utilizados. La evidencia no implica que un incremento de la oferta turística garantice trabajo adecuado.'))
marco <- insertar(marco,'# Factores individuales y diferencias territoriales',c(
  'La literatura sectorial distingue condiciones salariales, estabilidad y oportunidades de desarrollo. @rimini_temporales estudia la precariedad y las percepciones de los trabajadores estacionales en Italia. @trabajo_decente_hotel aborda las barreras para mejorar las condiciones laborales en hotelería.',
  '',
  'La composición de las actividades también importa: @subsectores_ingresos examina diferencias de ingresos turísticos por llegada asociadas a la distribución del empleo sectorial. Estos ingresos no equivalen a los salarios de los trabajadores.'))
marco <- insertar(marco,'# Brecha de investigación y planteamiento',c(
  'Para Ecuador, @linthon2024 muestra que las probabilidades de distintas condiciones laborales varían con educación, experiencia y género. En España, @casado2016 relaciona las diferencias salariales de hotelería con características de trabajadores y ocupaciones.',
  '',
  '@genero_indice identifica brechas de calidad laboral por género en hotelería, mientras que @sudamerica_mujeres analiza la participación femenina por sectores en Sudamérica y el Caribe. Una mayor participación laboral no demuestra mejores condiciones de empleo.'))
disc <- abrir('discusion_13d.qmd')
disc <- insertar(disc,'# Heterogeneidad de la oferta turística',c(
  'La evidencia de @meta_turismo2026 refuerza la necesidad de reportar mediciones alternativas y no solamente las especificaciones favorables. Su resultado sobre cantidad de empleo no es una estimación comparable con nuestra derivada de probabilidad de empleo adecuado.',
  '',
  'Los análisis de @faber2019 y @ribeiro2024 muestran que las relaciones económicas del turismo dependen del territorio y de su estructura productiva. Esto motiva investigar la influencia provincial, sin identificar por sí solo la razón de la elevada influencia de Pichincha.'))
disc <- insertar(disc,'# Alcance de los hallazgos e implicaciones',c(
  'Las brechas descriptivas por sexo y educación deben interpretarse como diferencias observadas entre ocupados. @linthon2024 y @casado2016 aportan antecedentes sobre composición individual y ocupacional, mientras @genero_indice y @sudamerica_mujeres distinguen calidad del trabajo y participación femenina.',
  '',
  'La heterogeneidad sectorial es consistente con la necesidad de distinguir actividades turísticas (@subsectores_ingresos). La estacionalidad y las condiciones de contratación discutidas por @rimini_temporales y @trabajo_decente_hotel constituyen posibles dimensiones de análisis futuro que nuestro indicador transversal no mide directamente.'))
nota <- c('','::: {.callout-note}',
  'Borrador provisional: 19 antecedentes con contraste parcial de contenido. Quedan 31 artículos temáticos pendientes de contraste y no se acredita lectura integral de los 50.',':::')
marco <- c(marco,nota); disc <- c(disc,nota)
claves <- unique(unlist(regmatches(c(marco,disc),gregexpr('@[[:alnum:]_]+',c(marco,disc)))))
stopifnot(all(sub('^@','',claves) %in% sel$clave))
escribir(marco,'marco_teorico_13e.qmd')
escribir(disc,'discusion_13e.qmd')
resumen <- data.frame(publicaciones=nrow(matriz),
  tematicos=sum(matriz$tipo=='article' & matriz$eje!='Metodologia'),
  contrastados=nrow(evidencia),
  tematicos_pendientes=sum(matriz$tipo=='article' & matriz$eje!='Metodologia' & !matriz$clave %in% evidencia$clave),
  lecturas_integrales=sum(matriz$texto_completo_revisado=='Si',na.rm=TRUE))
write.csv(resumen,'resultados/auditoria/resumen_bibliografico_13e.csv',row.names=FALSE)
print(resumen,row.names=FALSE)
cat('\nSCRIPT 13E COMPLETADO: CONTRASTE PARCIAL\n')
cat('CAPITULOS ORIGINALES Y BASES SIN MODIFICACIONES\n')
