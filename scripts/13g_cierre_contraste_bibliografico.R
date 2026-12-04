# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 13G: AMPLIACION DE EVIDENCIA Y BORRADORES
# Ejecutar desde la raiz del proyecto. No instala paquetes ni reestima modelos.
stopifnot(file.exists('_quarto.yml'))
leer <- function(p) {
  stopifnot(file.exists(p), file.info(p)$size > 0)
  read.csv(p, stringsAsFactors=FALSE, fileEncoding='UTF-8', na.strings='')
}
matriz <- leer('documentacion/matriz_revision_13f.csv')
prev <- leer('documentacion/evidencia_13f.csv')
stopifnot(nrow(matriz)==60, nrow(prev)==32, !anyDuplicated(matriz$clave))
# Evidencia consultada: resumen o secciones publicas, no lectura integral.
filas <- list(
  c("suecia_regional",
    "https://www.tandfonline.com/doi/full/10.1080/09669582.2021.1924757",
    "Modelo regional insumo-producto y desagregación ocupacional, Jämtland 2008-2016.",
    "Describe cambios de multiplicadores de empleo y diferencias ocupacionales en los beneficios del turismo.",
    "Región sueca; no estima empleo adecuado individual.",
    "Extractos indexados"),
  c("brecha_espana",
    "https://journals.sagepub.com/doi/10.1177/1938965520971273",
    "Comparación salarial por género en hotelería española y resto de la economía.",
    "La brecha salarial se relaciona con antigüedad, ocupación, supervisión y segregación empresarial; aumenta en salarios altos.",
    "Salarios y no empleo adecuado; componente no explicado no prueba discriminación causal.",
    "Resumen"),
  c("elasticidades_turismo",
    "https://journals.sagepub.com/doi/10.1177/13548166261473021",
    "Panel de 64 países 2010-2023; efectos fijos bidireccionales y ventanas móviles de cinco años.",
    "Elasticidades heterogéneas; estimación base positiva pero imprecisa. El crecimiento turístico no garantiza creación de empleo.",
    "Empleo agregado; no equivale a calidad laboral ni al índice provincial transversal.",
    "Resumen"),
  c("genero_salarios2023",
    "https://link.springer.com/article/10.2478/mmcks-2023-0024",
    "Ecuaciones estructurales PLS-SEM y análisis importancia-desempeño.",
    "Relaciona capital humano, condiciones laborales y mercado con salarios; examina diferencias por género.",
    "Limitación en diseño de constructos; no mide empleo adecuado ecuatoriano.",
    "Resumen"),
  c("grecia_regional",
    "https://jeej.wunu.edu.ua/index.php/enjee/article/view/1878",
    "Regresiones regionales de turismo receptor y empleo, Grecia 2009-2022.",
    "Reporta relaciones positivas con empleo de alojamiento, empleo regional y encadenamientos con proveedores.",
    "Cantidad de empleo; no permite inferir calidad laboral individual.",
    "Resumen"),
  c("brecha_distribucion",
    "https://ideas.repec.org/a/sae/toueco/v30y2024i4p996-1020.html",
    "Comparación sectorial de determinantes de brechas salariales a lo largo de la distribución.",
    "La brecha aumenta en hotelería y agencias, mientras disminuye en transporte al ascender en la distribución salarial.",
    "Diferencias sectoriales salariales; no mide empleo adecuado.",
    "Resumen"),
  c("cuenca_alojamiento",
    "https://revistas.uazuay.edu.ec/html/revistas/UVERDAD/088/ARTICULO9/",
    "Estudio cualitativo descriptivo transversal de hotelería de Cuenca; muestreo por conveniencia.",
    "Documenta penalización de maternidad, concentración ocupacional femenina y desigualdades laborales.",
    "Caso local cualitativo; no permite estimar prevalencias nacionales ni causalidad.",
    "Resumen y metodología"),
  c("peru_genero",
    "https://ideas.repec.org/a/eee/anture/v115y2025ics0160738325001513.html",
    "Etnografía de mujeres mestizas en Pisac, Perú, con enfoque feminista decolonial.",
    "El turismo abre espacios de autonomía económica y apoyo mutuo, pero también reproduce normas patriarcales.",
    "Estudio cualitativo local; no estima empleo adecuado.",
    "Resumen"),
  c("brasil_genero",
    "https://ojsull.webs.ull.es/index.php/Revista/article/view/3728",
    "Análisis cuantitativo de registros RAIS 2019 del empleo formal turístico brasileño.",
    "Identifica segregación horizontal de actividades y ocupaciones por género.",
    "Solo empleo formal de Brasil; no generalizar a todos los ocupados de Ecuador.",
    "Resumen"),
  c("cruceros_calidad",
    "https://research.polyu.edu.hk/en/publications/job-quality-and-work-engagement-in-the-cruise-industry/",
    "Regresiones con 353 trabajadores de cruceros, oficiales y no oficiales.",
    "Reporta precariedad, especialmente entre no oficiales, y asociación de condiciones con compromiso laboral.",
    "Sector marítimo específico; compromiso laboral no equivale a empleo adecuado.",
    "Resumen institucional"),
  c("mendez2026",
    "https://investigacionesturisticas.ua.es/article/view/30790",
    "Comparación cuantitativa de doce países UE con Eurostat, ILOSTAT y EIGE.",
    "Persisten desventajas femeninas en remuneración y contratos pese a la amplia participación laboral.",
    "Comparación europea agregada; no estima probabilidad individual ecuatoriana.",
    "Resumen"),
  c("calidad_desempaquetada",
    "https://pure.psu.edu/en/publications/job-quality-unpacked-dimensions-and-determinants/",
    "Encuesta de 3784 personas y regresiones de diez dimensiones de calidad laboral.",
    "Además de remuneración, seguridad percibida, sentido del trabajo y relaciones laborales explican calidad percibida.",
    "Medición subjetiva distinta del empleo adecuado y no exclusiva de turismo.",
    "Resumen institucional"),
  c("bakas2018",
    "https://researchportal.ulisboa.pt/pt/publications/a-critical-approach-to-the-gender-wage-gap-in-tourism-labor/",
    "Análisis temático de grupos focales de gestores turísticos portugueses en 2013-2014.",
    "Documenta persistencia de desigualdades de género a pesar de medidas de remuneración objetiva.",
    "Narrativas de gestores; no estima brechas de probabilidad de empleo adecuado.",
    "Resumen institucional"),
  c("campos2019",
    "https://doi.org/10.1108/IJCHM-10-2017-0675",
    "Estimación de multiplicadores de empleo hotelero y restauración por género en países UE.",
    "La capacidad de generar puestos de trabajo varía entre países, especialmente para empleo femenino.",
    "Extracto indexado; acceso directo restringido. Multiplicadores no miden calidad.",
    "Extractos indexados"),
  c("mooney2020",
    "https://openrepository.aut.ac.nz/items/3d5db77d-22ff-44b4-b460-6b5949e958a7",
    "Artículo conceptual sobre enfoques críticos de género en gestión turística y hotelera.",
    "Cuestiona marcos que reproducen estereotipos y propone una agenda crítica de investigación.",
    "No es estimación empírica de empleo ni de discriminación en Ecuador.",
    "Resumen institucional"),
  c("nassani2019",
    "https://ideas.repec.org/a/eee/jpolmo/v41y2019i2p234-254.html",
    "Análisis internacional de turismo, finanzas e indicadores de empoderamiento femenino.",
    "Reporta relaciones favorables con participación laboral femenina y paridad educativa.",
    "Indicadores agregados; no equivale a calidad de empleo individual ni identifica mecanismo en Ecuador.",
    "Resumen indexado"),
  c("oliver_sard",
    "https://www.researchgate.net/publication/339699764_Gender_Wage_Gap_in_Hospitality",
    "Análisis de brechas salariales en hotelería.",
    "Identifica segregación femenina en puestos peor remunerados y componentes salariales no explicados.",
    "Resumen disponible; factores omitidos pueden explicar parte de la brecha. No mide empleo adecuado.",
    "Resumen indexado"),
  c("pena2020",
    "https://ideas.repec.org/a/gam/jsusta/v12y2020i13p5480-d381437.html",
    "Análisis exploratorio UE-28, 2009-2018, turismo y ODS 5 y 8.",
    "Los países del este europeo muestran indicadores relativamente favorables de empleo y brecha salarial, pero menor remuneración ponderada por PIB.",
    "Comparación agregada y exploratoria; no equivale a empleo adecuado individual.",
    "Resumen indexado")
)
nuevas <- as.data.frame(do.call(rbind,filas),stringsAsFactors=FALSE)
names(nuevas) <- c('clave','fuente','metodo','hallazgo','limite','seccion')
nuevas$alcance <- ifelse(grepl('indexado',nuevas$seccion,ignore.case=TRUE),
  'Extracto del resumen indexado; no lectura integral',
  'Resumen o secciones seleccionadas; no lectura integral')
nuevas$fecha_revision <- '2026-12-01'
stopifnot(nrow(nuevas)==18, all(nuevas$clave %in% matriz$clave),
          !anyDuplicated(c(prev$clave,nuevas$clave)))
objetivo <- matriz$clave[matriz$tipo=='article' & matriz$eje!='Metodologia']
stopifnot(length(objetivo)==50, setequal(nuevas$clave,setdiff(objetivo,prev$clave)))
evidencia <- rbind(prev,nuevas[names(prev)])
stopifnot(nrow(evidencia)==50, setequal(evidencia$clave,objetivo))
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
# No modificar la columna de lecturas integrales ni sobreescribir 13F.
write.csv(evidencia,'documentacion/evidencia_13g.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
write.csv(matriz,'documentacion/matriz_revision_13g.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
pendientes <- matriz[!matriz$clave %in% evidencia$clave,]
write.csv(pendientes,'documentacion/pendientes_revision_13g.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
# Generar bibliografia provisional para los 50 antecedentes.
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
escribir(c('% Bibliografia provisional: contraste parcial de 50 fuentes.',entradas),'referencias_13g.bib')
# Ampliar los borradores existentes sin alterar originales.
abrir <- function(nombre) {
  x <- readLines(file.path(carpeta,nombre),encoding='UTF-8',warn=FALSE)
  x <- sub('referencias_13f.bib','referencias_13g.bib',x,fixed=TRUE)
  x <- gsub(' — borrador de revisión',' — borrador ampliado',x,fixed=TRUE)
  k <- which(x=='::: {.callout-note}')
  if(length(k)) x <- x[seq_len(k[1]-1)]
  x
}
insertar <- function(x,antes,texto) {
  k <- match(antes,x); stopifnot(!is.na(k))
  append(x,c(texto,''),after=k-1L)
}
marco <- abrir('marco_teorico_13f.qmd')
disc <- abrir('discusion_13f.qmd')
marco <- insertar(marco,"# Calidad del empleo y heterogeneidad sectorial",c(
  "La perspectiva territorial de @suecia_regional desagrega los beneficios económicos del turismo por ocupación. @grecia_regional estudia los encadenamientos del turismo con el empleo regional y @elasticidades_turismo muestra que las elasticidades laborales varían entre países. El multiplicador de empleo femenino también difiere según el contexto nacional [@campos2019].",
  "",
  "En conjunto, estos estudios permiten distinguir el volumen de empleo de las condiciones laborales. @pena2020 examina los ODS 5 y 8 en la Unión Europea y documenta diferencias entre empleo, igualdad y remuneración."))
marco <- insertar(marco,"# Factores individuales y diferencias territoriales",c(
  "@calidad_desempaquetada distingue diez dimensiones de calidad laboral, incluyendo aspectos no monetarios. En cruceros, @cruceros_calidad reporta condiciones precarias especialmente entre trabajadores no oficiales. Ambas investigaciones ilustran dimensiones que nuestra variable binaria de empleo adecuado no identifica."))
marco <- insertar(marco,"# Brecha de investigación y planteamiento",c(
  "La evidencia sobre hotelería española indica que las desigualdades salariales se relacionan con la composición ocupacional y otras características [@brecha_espana; @genero_salarios2023; @oliver_sard]. @brecha_distribucion muestra que estas diferencias varían entre actividades y niveles salariales. @bakas2018 y @mooney2020 aportan perspectivas críticas sobre las normas de género en el turismo.",
  "",
  "En América Latina, @cuenca_alojamiento identifica barreras de género en hoteles de Cuenca; @peru_genero examina la autonomía económica y las normas familiares en Pisac, y @brasil_genero documenta segregación ocupacional en Brasil. @mendez2026 y @nassani2019 aportan evidencia internacional sobre participación femenina, condiciones contractuales y empoderamiento. Ninguno de estos resultados equivale a nuestro indicador individual de empleo adecuado."))
disc <- insertar(disc,"# Heterogeneidad de la oferta turística",c(
  "La heterogeneidad de las elasticidades de empleo descrita por @elasticidades_turismo y los encadenamientos regionales examinados por @grecia_regional y @suecia_regional permiten contextualizar la sensibilidad territorial. Sin embargo, el presente análisis no identifica encadenamientos productivos ni mide cambios temporales del empleo."))
disc <- insertar(disc,"# Alcance de los hallazgos e implicaciones",c(
  "La investigación de @cuenca_alojamiento evidencia barreras de género en la hotelería ecuatoriana. Las diferencias ocupacionales en Brasil [@brasil_genero] y las desigualdades salariales por subsector [@brecha_distribucion] respaldan la necesidad de no tratar la oferta turística como homogénea. No permiten atribuir causalmente nuestras brechas individuales al turismo.",
  "",
  "Las dimensiones no monetarias destacadas por @calidad_desempaquetada y las condiciones de trabajo estudiadas por @cruceros_calidad refuerzan la distinción entre empleo adecuado y calidad laboral multidimensional. Las implicaciones de política deben interpretarse considerando la incertidumbre del jackknife y la influencia de Pichincha."))
nota <- c('','::: {.callout-note}',
  'Borrador provisional: 50 antecedentes temáticos con contraste parcial. No se acredita lectura integral, arbitraje ni verificación definitiva de todas las afirmaciones. Los cuatro artículos metodológicos y las seis publicaciones de otro tipo se conservan separados.',':::')
marco <- c(marco,nota); disc <- c(disc,nota)
claves <- unique(unlist(regmatches(c(marco,disc),gregexpr('@[[:alnum:]_]+',c(marco,disc)))))
stopifnot(setequal(sub('^@','',claves),sel$clave))
escribir(marco,'marco_teorico_13g.qmd')
escribir(disc,'discusion_13g.qmd')
resumen <- data.frame(publicaciones=nrow(matriz),
  tematicos=sum(matriz$tipo=='article' & matriz$eje!='Metodologia'),
  contrastados=nrow(evidencia),
  tematicos_pendientes=sum(matriz$tipo=='article' & matriz$eje!='Metodologia' & !matriz$clave %in% evidencia$clave),
  lecturas_integrales=sum(matriz$texto_completo_revisado=='Si',na.rm=TRUE))
write.csv(resumen,'resultados/auditoria/resumen_bibliografico_13g.csv',row.names=FALSE)
stopifnot(resumen$contrastados==50, resumen$tematicos_pendientes==0)
print(resumen,row.names=FALSE)
cat('\nSCRIPT 13G COMPLETADO: CONTRASTE PARCIAL\n')
cat('CAPITULOS ORIGINALES Y BASES SIN MODIFICACIONES\n')
