# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 14: INTEGRACION DEL INFORME QUARTO (VERSION DE REVISION)
# Ejecutar desde la raiz. No instala paquetes ni reestima modelos.
# Respalda los archivos que reemplaza. El render se ejecuta por separado.
local({
stopifnot(file.exists('_quarto.yml'),requireNamespace('yaml',quietly=TRUE),
          requireNamespace('knitr',quietly=TRUE))
leer <- function(p) {
  stopifnot(file.exists(p),file.info(p)$size>0)
  read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings='')
}
tab <- function(p) leer(file.path('resultados/tablas/finales',p))
res <- tab('resumen_resultados.csv'); nac <- tab('T01_empleo_nacional.csv')
desc <- tab('T02_descriptivos_individuales.csv'); car <- tab('T03_empleo_caracteristicas.csv')
prov <- tab('T04_resultados_provinciales.csv'); cor <- tab('T05_correlaciones_provinciales.csv')
coef <- tab('T06_coeficientes_completos.csv'); mod <- tab('T07_modelos_turismo.csv')
rob <- tab('T08_robustez.csv'); loo <- tab('T09_influencia_provincial.csv')
inf <- tab('T10_inferencia_modelo_principal.csv'); cr2 <- tab('T11_estado_CR2.csv')
diag <- tab('T12_diagnosticos.csv')
# 40B: resultados CR2 linealizado integrados mediante script 40.
cr2_nombre <- 'CR2 linealizado - Satterthwaite'
stopifnot(nrow(inf)==4L, sum(inf$inferencia==cr2_nombre)==1L,
          nrow(cr2)==1L, identical(cr2$estado,'Calculado (linealizado)'),
          is.finite(cr2$p_valor), is.na(cr2$efecto_marginal_pp))
cr2_fila <- inf[inf$inferencia==cr2_nombre,,drop=FALSE]
stopifnot(abs(cr2_fila$p_valor-cr2$p_valor)<1e-10)
mat <- read.csv('documentacion/matriz_revision_13g.csv',stringsAsFactors=FALSE,
                fileEncoding='UTF-8',na.strings='')
ev <- read.csv('documentacion/evidencia_13g.csv',stringsAsFactors=FALSE,fileEncoding='UTF-8')
stopifnot(nrow(res)==1,nrow(nac)==1,nrow(prov)==24,nrow(mod)==8,nrow(rob)==10,
          nrow(loo)==24,nrow(inf)==4,nrow(mat)==60,nrow(ev)==50,
          !anyDuplicated(mat$clave),!anyDuplicated(ev$clave),
          setequal(ev$clave,mat$clave[mat$tipo=='article' & mat$eje!='Metodologia']),
          sum(prov$observaciones)==res$observaciones,res$observaciones==161906,
          res$provincias==24,abs(res$coef_principal-.28502347)<1e-5)
# 1. Preparar borradores y bibliografia, sin tocar los originales todavia.
bor <- 'documentacion/borradores'
abrir <- function(n) {
  p <- file.path(bor,n); stopifnot(file.exists(p),file.info(p)$size>0)
  x <- readLines(p,encoding='UTF-8',warn=FALSE)
  if(length(x)>1 && x[1]=='---') {
    k <- which(x=='---'); stopifnot(length(k)>=2); x <- x[-seq_len(k[2])]
  }
  # Sustituir nota de etapa por una limitacion editorial explicita.
  k <- which(x=='::: {.callout-note}')
  if(length(k)) x <- x[seq_len(k[1]-1L)]
  x <- sub('^# ','## ',x)
  x
}
marco <- c('# Marco teórico','',abrir('marco_teorico_13g.qmd'),'',
  'La revisión de literatura comprende 50 artículos temáticos contrastados mediante resúmenes o secciones disponibles. No constituye una revisión sistemática ni acredita la lectura integral de todos los textos. La matriz documental permite identificar la fuente, el alcance y las limitaciones de cada contraste.','')
disc <- c('# Discusión','',abrir('discusion_13g.qmd'))
# Normalizar el aviso de formato del 13D sin alterar cifras.
disc <- gsub('161,906','161.906',disc,fixed=TRUE)
disc <- c(disc,'','Los antecedentes se interpretan dentro del alcance de la evidencia consultada; las comparaciones no sustituyen una verificación integral de las publicaciones.','')
bib <- readLines(file.path(bor,'referencias_13g.bib'),encoding='UTF-8',warn=FALSE)
# Dos referencias metodologicas consultadas en sus fichas y resumen.
met <- mat[match(c('mackinnon_guia','mackinnon_logit'),mat$clave),]
stopifnot(nrow(met)==2,!anyNA(met[c('autores','anio','titulo','publicacion','doi')]))
limpiar <- function(x) if(is.na(x)) '' else as.character(x)
for(i in seq_len(nrow(met))) {
 a <- met[i,]; campos <- c(author=a$autores,title=paste0('{',a$titulo,'}'),
   year=a$anio,journal=a$publicacion,volume=a$volumen,number=a$numero,
   pages=a$paginas,doi=a$doi,url=paste0('https://doi.org/',a$doi))
 campos <- vapply(campos,limpiar,character(1)); campos <- campos[nzchar(campos)]
 bib <- c(bib,'',paste0('@article{',a$clave,','),
   paste0('  ',names(campos),' = {',campos,'}',ifelse(seq_along(campos)<length(campos),',','')),'}')
}
# Fuentes oficiales: documentar acceso y no inventar metadatos no confirmados.
bib <- c(bib,'',
 '@misc{inec_enemdu,',
 '  author = {{Instituto Nacional de Estadística y Censos}},',
 '  title = {{ENEMDU anual: microdatos y documentación 2025}},',
 '  url = {https://www.ecuadorencifras.gob.ec/enemdu-anual/}', '}',
 '@misc{mintur_catastro,',
 '  author = {{Ministerio de Turismo del Ecuador}},',
 '  title = {{Catastro turístico total}},',
 '  url = {https://www.datosabiertos.gob.ec/dataset/catastro-turistico-total}', '}',
 '@misc{inec_poblacion,',
 '  author = {{Instituto Nacional de Estadística y Censos}},',
 '  title = {{Estimaciones y proyecciones de población}},',
 '  url = {https://www.ecuadorencifras.gob.ec/proyecciones-poblacionales/}', '}',
 '@misc{inec_esi,',
 '  author = {{Instituto Nacional de Estadística y Censos}},',
 '  title = {{Registro estadístico de entradas y salidas internacionales}},',
 '  url = {https://www.ecuadorencifras.gob.ec/entradas-y-salidas-internacionales/}', '}')
# 27D: saneamiento editorial al integrar; conservar matrices de evidencia originales.
# Los valores list(...) son fechas serializadas, no numeros de fasciculo confirmados.
bib <- bib[!grepl('^[[:space:]]*number = [{]list[(]',bib)]
bib <- gsub('&amp;','&',bib,fixed=TRUE)
bib <- gsub("Universidade Federal de Minas Gerais (Brasil) and Sousa, Ana Letícia and Gonçalves, Caio César Soares and Fundação João Pinheiro (Brasil) and Faria, Diomira Maria Cicci Pinto and Universidade Federal de Minas Gerais (Brasil)","Sousa, Ana Letícia and Gonçalves, Caio César Soares and Faria, Diomira Maria Cicci Pinto",bib,fixed=TRUE)
bib <- gsub('DARVIDOU, Konstantia and SISKOS, Evangelos',
            'Darvidou, Konstantia and Siskos, Evangelos',bib,fixed=TRUE)
# 28E: ajustes bibliograficos permanentes, sin modificar las cifras.
reemplazar_28e <- function(x, anterior, nuevo) {
  stopifnot(sum(grepl(anterior, x, fixed=TRUE)) == 1L)
  sub(anterior, nuevo, x, fixed=TRUE)
}
marco <- reemplazar_28e(marco,
  "@choy1995 ilustra que las remuneraciones y la satisfacción laboral no tienen por qué evolucionar de la misma manera.",
  "En los empleos turísticos de Hawái estudiados por @choy1995 coexistieron remuneraciones heterogéneas y elevada satisfacción laboral.")
marco <- reemplazar_28e(marco,
  "@alcivar2020 documenta carencias en prevención de riesgos laborales en Ecuador, una dimensión no observada en nuestra definición binaria.",
  "@alcivar2020 documenta carencias en prevención de riesgos laborales en Ecuador con información de 2018, una dimensión no observada en nuestra definición binaria.")
marco <- reemplazar_28e(marco,
  "[@brecha_espana; @genero_salarios2023; @oliver_sard].",
  "[@brecha_espana; @oliver_sard]. Por separado, @genero_salarios2023 examina mediante PLS-SEM la relación de los salarios con el capital humano, las condiciones laborales y el mercado, y reporta diferencias reducidas por género.")
marco <- reemplazar_28e(marco,
  "@bakas2018 y @mooney2020 aportan perspectivas críticas sobre las normas de género en el turismo.",
  "@bakas2018 y @mooney2020 aportan perspectivas críticas sobre las normas de género en el turismo; el segundo trabajo cuestiona los enfoques que reproducen estereotipos, sin estimar una magnitud econométrica para Ecuador.")
marco <- reemplazar_28e(marco,
  "@elasticidades_turismo muestra que las elasticidades laborales varían entre países.",
  "@elasticidades_turismo documenta heterogeneidad de las elasticidades laborales entre países y una estimación de referencia positiva pero imprecisa.")
marco <- reemplazar_28e(marco,
  "La revisión de literatura comprende 50 artículos temáticos contrastados mediante resúmenes o secciones disponibles. No constituye una revisión sistemática ni acredita la lectura integral de todos los textos. La matriz documental permite identificar la fuente, el alcance y las limitaciones de cada contraste.",
  "La revisión de literatura comprende 50 artículos temáticos. El contraste documental al 3 de diciembre de 2026 registra 8 artículos con secciones o extractos sustantivos y 42 con resúmenes o extractos parciales. Ninguna lectura integral está certificada. No constituye una revisión sistemática. Las matrices de contraste 28C y 28D documentan las fuentes, el alcance y las limitaciones de la evidencia consultada.")
disc <- reemplazar_28e(disc,
  "La movilidad entre sectores descrita por @atraccion_hotel es una posible línea de análisis futuro, no un mecanismo comprobado en este estudio.",
  "La asociación entre vacantes y salarios de la hotelería estadounidense y la rotación voluntaria en otros sectores descrita por @atraccion_hotel constituye una posible línea de análisis futuro; no demuestra movilidad individual hacia el turismo ni un mecanismo comprobado en este estudio.")
disc <- reemplazar_28e(disc,
  "La investigación de @cuenca_alojamiento evidencia barreras de género en la hotelería ecuatoriana.",
  "La investigación cualitativa de @cuenca_alojamiento identifica barreras de género en hoteles de Cuenca; su alcance local no permite generalizar prevalencias al conjunto de Ecuador.")
disc <- reemplazar_28e(disc,
  "(@subsectores_ingresos)",
  "[@subsectores_ingresos]")
disc <- reemplazar_28e(disc,
  "En el Logit ajustado, una unidad adicional del índice turístico se asocia con una derivada promedio de 5,31 puntos porcentuales en la probabilidad de empleo adecuado.",
  "En el Logit ajustado, el efecto marginal promedio es de 5,31 puntos porcentuales por unidad del índice turístico estandarizado. Esta derivada local ponderada no equivale a un cambio discreto exacto ni identifica un efecto causal.")
# 40B: actualizar el borrador 13G solo despues de aplicar las correcciones 28E.
disc <- reemplazar_28e(disc,
  'La inferencia jackknife provincial arroja un valor p de 0,169834 para el coeficiente del modelo principal. No se rechaza la hipótesis nula al 5 % con este método. La incertidumbre debe interpretarse considerando que el indicador turístico solo varía entre 24 provincias y que Pichincha tiene influencia elevada.',
  sprintf('La inferencia CR2 linealizada arroja un valor p de %s (gl de Satterthwaite: %s), frente a %s con jackknife provincial, para el coeficiente del modelo principal. No se rechaza la hipótesis nula al 5 %% con estos métodos. El indicador turístico solo varía entre 24 provincias y Pichincha tiene influencia elevada; su apalancamiento máximo es 0,7034. Los grados de libertad CR2 reflejan la información efectiva para el contraste bajo la varianza de trabajo adoptada, no el número de provincias.',formatC(cr2$p_valor,format='f',digits=6,decimal.mark=','),formatC(cr2$gl,format='f',digits=3,decimal.mark=','),formatC(res$p_jackknife,format='f',digits=6,decimal.mark=',')))
disc <- reemplazar_28e(disc,
  'La prueba CR2 permanece registrada como Pendiente. No se dispone de un resultado CR2 que permita sustentar inferencias adicionales.',
  'El contraste CR2 linealizado refuerza la cautela: el intervalo del coeficiente incluye cero. Ello no prueba ausencia de asociación. La corrección corresponde al coeficiente y no al AME; no sustituye la inferencia de la encuesta ni equivale al CR2 directo del GLM.')
disc <- reemplazar_28e(disc,
  'Los intervalos Taylor, HC1 provincial y jackknife se reportan por separado.',
  'Los intervalos Taylor, HC1 provincial, CR2 linealizado y jackknife se reportan por separado.')
disc <- reemplazar_28e(disc,
  'la incertidumbre del jackknife y la influencia de Pichincha.',
  'la incertidumbre de CR2 linealizado y jackknife y la influencia de Pichincha.')
# Usar el anio del numero definitivo (64, 2026/1); la ficha temprana cita 2024.
i28e <- which(trimws(bib) == "@article{carriel_informalidad,")
stopifnot(length(i28e) == 1L)
f28e <- which(seq_along(bib) > i28e & trimws(bib) == "}")[1L]
stopifnot(!is.na(f28e))
bib[i28e:f28e] <- reemplazar_28e(bib[i28e:f28e], "year = {2024}", "year = {2026}")
# 2. Introduccion y metodologia coherentes con el diseno transversal.
index <- c('# Presentación {-}','',
 'Universidad Nacional de Loja — Carrera de Economía.','',
 'Investigación sobre la asociación entre intensidad de oferta turística registrada y empleo adecuado en Ecuador, con datos laborales de 2025.','',
 'Versión integrada para revisión académica. El análisis es asociativo y el contraste de literatura es parcial. Las limitaciones y los pendientes documentales se mantienen explícitos.','',
 '## Resumen','',
 sprintf('Este estudio analiza la asociación entre la intensidad provincial de la oferta turística registrada y el empleo adecuado de las personas ocupadas en Ecuador. Utiliza la ENEMDU anual 2025, el catastro turístico y proyecciones poblacionales de las 24 provincias. La estrategia combina diseño muestral complejo, modelos de elección binaria y pruebas de sensibilidad territorial. El Logit ajustado presenta una asociación positiva (AME: %s puntos porcentuales), cuya significancia es sensible a la medición del turismo y a la exclusión de Pichincha. Taylor y HC1 provincial rechazan la hipótesis nula al 5 %%; CR2 linealizado y jackknife provincial no lo hacen. Los resultados son asociativos y no identifican causalidad.',formatC(res$ame_principal_pp,format='f',digits=2,decimal.mark=',')),'',
 '**Palabras clave:** turismo; empleo adecuado; Ecuador; diseño muestral; Logit.','')
intro <- c('# Introducción','',
 'El turismo puede ampliar la demanda de servicios y empleo en los territorios. Sin embargo, más actividad no supone necesariamente mejores condiciones laborales. En Ecuador, las diferencias territoriales y la heterogeneidad de los mercados de trabajo motivan evaluar la relación entre oferta turística registrada y empleo adecuado.','',
 'La pregunta de investigación es: ¿qué asociación existe entre la intensidad provincial de la oferta turística registrada y la probabilidad de empleo adecuado de las personas ocupadas en Ecuador durante 2025?','',
 '## Objetivo general','',
 'Analizar la asociación entre la intensidad provincial de la oferta turística registrada y la probabilidad individual de empleo adecuado en Ecuador, considerando características sociodemográficas y la incertidumbre estadística.','',
 '## Objetivos específicos','',
 '- Construir y documentar una medida comparable de intensidad de oferta turística en las 24 provincias.',
 '- Describir el empleo adecuado y su heterogeneidad territorial e individual con ponderación de encuesta.',
 '- Estimar la asociación mediante modelos de elección binaria y evaluar su sensibilidad a la medición, la inferencia y las provincias influyentes.','',
 '## Hipótesis de trabajo','',
 'Se evalúa si el coeficiente del índice turístico es distinto de cero, con una expectativa de asociación positiva. Esta expectativa orienta la interpretación, no constituye una hipótesis prerregistrada. No se establece una relación causal.','')
metod <- c('# Metodología','',
 '## Diseño, población y unidad de análisis','',
 'Estudio cuantitativo, observacional y transversal. La unidad de análisis laboral corresponde a registros de personas ocupadas de 15 años o más de la ENEMDU anual 2025; la variable explicativa turística es provincial. Se conserva el dominio de ocupados (161.906 registros), incluidos 450 ocupados no clasificados, y se evalúa su exclusión como sensibilidad.','',
 '## Fuentes y reconstrucción','',
 'Se reconstruyó la base a partir de los microdatos de la ENEMDU anual 2025 [@inec_enemdu] y del archivo del catastro turístico identificado como primera quincena de febrero de 2025 [@mintur_catastro]. Se homologaron las claves provinciales y se verificó la cobertura de las 24 provincias. El catastro contiene 30.051 registros, de los cuales 29.328 figuran como ratificados y 29.318 corresponden a números de registro ratificados distintos. Un número de registro no equivale necesariamente a un establecimiento físico activo.','',
 'Los scripts 05, 06 y 07 reconstruyen los registros laborales, integran las fuentes mediante clave provincial y calculan el indicador. La auditoría 35B verificó cuatro uniones, la conservación de doce variables individuales y los identificadores de los registros reconstruidos, sin multiplicación de filas. Los 161.906 ocupados comprenden 70.722 registros con empleo adecuado y 91.184 en las demás categorías, sin errores de codificación detectados. La base provisional sin identificadores solo pudo contrastarse de forma agregada.','',
 'La población provincial se obtuvo de las proyecciones del INEC [@inec_poblacion] mediante pobecu 0.3.1. Se usa 2024 como denominador principal y 2025 como sensibilidad. La auditoría 34B verificó las 48 cifras provinciales de 2024 y 2025 frente al archivo oficial Tabulados_Estimacion_Proyeccion_v2.xlsx (revisión 2024, hojas 2.1 y 2.2); no se detectaron diferencias. La fecha efectiva de extracción del catastro permanece pendiente.','',
 'Las entradas internacionales por turismo del registro ESI 2025 [@inec_esi] se conservaron para auditoría complementaria. La provincia de la jefatura migratoria no identifica el destino turístico; además, solo 13 provincias registraron entradas bajo los filtros aplicados. Las 11 restantes se mantienen como no observadas, no se imputan como cero. ESI no integra el indicador principal.','',
 '## Variables','',
 'La variable dependiente toma valor 1 si la condición de actividad es empleo adecuado/pleno (condact = 1) y 0 para las demás categorías de ocupación (condact = 2 a 6). Es una aproximación a la calidad del empleo, no un índice multidimensional ni una medida exclusiva de trabajadores turísticos.','',
 'Para la provincia $p$, el indicador se construye como:','',
 '$$T_p = 10000\\frac{R_p}{P_{p,2024}},\\qquad Z_p=\\frac{\\ln(T_p)-\\overline{\\ln(T)}}{s_{\\ln(T)}}$$','',
 'donde $R_p$ es el número de registros ratificados distintos y $P_{p,2024}$ es la población proyectada. La media y desviación estándar se calculan dando igual peso a cada una de las 24 provincias. No mide crecimiento temporal, gasto ni llegadas de turistas.','',
 'La normalización por población facilita la comparación entre provincias de diferente tamaño; el logaritmo atenúa la asimetría y la estandarización facilita la interpretación. El denominador de 2024 precede al año laboral 2025, pero no garantiza exogeneidad. Se evaluaron alternativas por población, identificador, estado del registro, alojamiento y oferta absoluta. El alojamiento ratificado comprende 5.158 filas y 5.145 combinaciones distintas de RUC y código de establecimiento; ambas definiciones se contrastaron por separado en 36C.','',
 'Los controles son edad, edad al cuadrado, sexo femenino, residencia urbana y nivel educativo categórico (educación básica como referencia).','',
 '## Diseño muestral','',
 'Se construye el diseño de encuesta con UPM, estrato y factor de expansión fexp en la base completa (334.786 registros), y se obtiene el dominio de ocupados mediante subsetting del diseño. El diseño tiene 150 estratos, 7.780 UPM y 7.630 grados de libertad. No se aplica una división arbitraria de los pesos ni una corrección por población finita no documentada.','',
 'La auditoría 37 verificó los identificadores y ponderaciones, la ausencia de estratos con una sola UPM y la concordancia con el diseño guardado. Para la proporción nacional se conserva el intervalo t con los grados de libertad del diseño. Los 7.630 grados de libertad muestrales no equivalen a los grados de libertad de la inferencia agrupada por provincia.','',
 '## Especificación econométrica','',
 'El Logit ajustado (M2) es la especificación principal:','',
 '$$\\Pr(Y_{ip}=1\\mid Z_p,X_i)=\\Lambda(\\alpha+\\beta Z_p+\\gamma^\\top X_i),\\qquad \\Lambda(t)=\\frac{1}{1+e^{-t}}$$','',
 'Se estima también un Logit sin controles (M1), un Probit ajustado (M3) y un modelo lineal de probabilidad ajustado (M4). No se incluyen efectos fijos provinciales porque absorberían el indicador turístico, constante dentro de cada provincia.','',
 'El efecto marginal promedio (AME) del Logit se calcula como una derivada local ponderada:','',
 '$$AME=100\\,\\hat\\beta\\frac{\\sum_i w_i\\hat p_i(1-\\hat p_i)}{\\sum_i w_i}$$','',
 'Se expresa en puntos porcentuales por unidad del índice estandarizado; no representa un cambio discreto exacto ni un efecto causal. Los intervalos de los AME se calculan mediante el método delta, condicional a los pesos y covariables observados.','',
 '## Inferencia y robustez','',
 'Se reportan por separado la varianza Taylor del diseño ENEMDU y la varianza HC1 agrupada por provincia con referencia t de 23 grados de libertad. La segunda considera la variación territorial de la exposición, pero no incorpora simultáneamente el diseño complejo. La literatura sobre inferencia agrupada motiva prestar atención al número de grupos y su influencia [@mackinnon_guia; @mackinnon_logit].','',
 'Se estiman seis indicadores alternativos, la exclusión de los ocupados no clasificados y 24 modelos que omiten una provincia a la vez, conservando la escala original del índice. Para el coeficiente principal se calcula la varianza jackknife provincial centrada en la media de los coeficientes de exclusión, con referencia t aproximada de 23 grados de libertad. No se estima AME jackknife.','',
 'Como comprobación complementaria, se calcula CR2 con grados de libertad de Satterthwaite sobre la representación linealizada de trabajo del Logit ponderado. Si $X$ es la matriz de regresores, $w_i$ los pesos normalizados y $v_i$ la varianza binomial ajustada, se transforma cada fila de $X$ por $\\sqrt{w_i v_i}$ y cada residuo de respuesta por $\\sqrt{w_i/v_i}$. Se adopta una varianza de trabajo identidad en esta escala transformada. La formulación de dimensión reducida fue contrastada con matrices completas y con clubSandwich 0.7.0 aplicado al modelo lineal de trabajo en datos simulados. No reproduce exactamente CR2 aplicado directamente al GLM ni incorpora simultáneamente el diseño complejo. Se calcula para el coeficiente turístico, no para el AME.','',
 '## Limitaciones','',
 'La asociación puede estar influida por estructura productiva, ingreso territorial, urbanización y otras características provinciales omitidas. El diseño transversal no identifica dirección causal ni cambios en el tiempo. No se presenta la estrategia como prerregistrada.','')
# 3. Generar tablas Markdown a partir de CSV, sin copiar cifras manualmente.
f <- function(x,d=2) formatC(x,format='f',digits=d,decimal.mark=',')
num <- function(x) format(x,big.mark='.',decimal.mark=',',scientific=FALSE,trim=TRUE)
pv <- function(x) ifelse(x<.0001,'< 0,0001',f(x,4))
# 27D: anchos relativos explicitos y etiquetas de presentacion (sin cambiar cifras).
anchos_tabla <- list(c(20,20,20,40),c(36,20,22,22),c(20,28,15,19,18),c(33,16,16,19,16),c(52,23,25),c(15,15,13,12,14,10,21),c(27,15,14,13,11,20),c(25,14,13,12,13,23),c(40,15,15,15,15),c(45,20,17,18),c(40,27,33))
texto_tabla <- list(integer(0),c(1),c(1,2),c(1),c(1),c(1,2),c(1),c(1),c(1),c(1),c(1))
etiquetas_tabla <- c(
  "calidad_empleo" = "Empleo adecuado",
  "indice_turistico" = "Índice turístico",
  "intensidad_turistica" = "Intensidad turística",
  "edad" = "Edad",
  "mujer" = "Mujer",
  "urbano" = "Urbano",
  "sexo" = "Sexo",
  "area_residencia" = "Área de residencia",
  "educacion_factor" = "Educación",
  "grupo_edad" = "Grupo de edad",
  "nivel_turistico" = "Nivel turístico",
  "Centro de alfabetizacion" = "Centro de alfabetización",
  "Educacion basica" = "Educación básica",
  "Educacion media/bachillerato" = "Educación media/bachillerato",
  "65 y mas" = "65 y más",
  "(Intercept)" = "Constante",
  "edad_cuadrado" = "Edad²",
  "educacion_factorNinguno" = "Educación: ninguna",
  "educacion_factorCentro de alfabetizacion" = "Educación: alfabetización",
  "educacion_factorEducacion media/bachillerato" = "Educación: media/bachillerato",
  "educacion_factorSuperior" = "Educación: superior",
  "Coeficiente" = "Coef.",
  "Empleo adecuado (%)" = "Adecuado (%)",
  "Por 10.000 hab." = "Por 10.000 hab.",
  "IC AME 95 %" = "IC 95 % AME",
  "Razón de momios" = "OR",
  "Poblacion 2025" = "Población 2025",
  "RUC + codigo ratificado" = "RUC + código ratificado",
  "Alojamiento por RUC + codigo" = "Alojamiento por RUC + código",
  "Sin galapagos" = "Sin Galápagos",
  "Sin pichincha" = "Sin Pichincha",
  "Pearson sin Galapagos" = "Pearson sin Galápagos",
  "Spearman sin Galapagos" = "Spearman sin Galápagos",
  "Predicciones fuera de [0,1]" = "Pred. fuera de [0,1]",
  "pichincha" = "Pichincha",
  "azuay" = "Azuay",
  "chimborazo" = "Chimborazo",
  "manabi" = "Manabí",
  "esmeraldas" = "Esmeraldas",
  "orellana" = "Orellana",
  "bolivar" = "Bolívar",
  "carchi" = "Carchi",
  "imbabura" = "Imbabura",
  "loja" = "Loja",
  "sucumbios" = "Sucumbíos",
  "zamora chinchipe" = "Zamora Chinchipe",
  "canar" = "Cañar",
  "galapagos" = "Galápagos",
  "cotopaxi" = "Cotopaxi",
  "pastaza" = "Pastaza",
  "morona santiago" = "Morona Santiago",
  "tungurahua" = "Tungurahua",
  "santo domingo de los tsachilas" = "Santo Domingo de los Tsáchilas",
  "napo" = "Napo",
  "el oro" = "El Oro",
  "santa elena" = "Santa Elena",
  "guayas" = "Guayas",
  "los rios" = "Los Ríos")
celda <- function(x) {
  x <- as.character(x)
  i <- match(x,names(etiquetas_tabla))
  x[!is.na(i)] <- unname(etiquetas_tabla[i[!is.na(i)]])
  gsub('< 0,0001',paste0('<','\u00a0','0,0001'),x,fixed=TRUE)
}
kt <- function(d,t) {
  k <- as.integer(sub('^Tabla ([0-9]+)[.].*$','\\1',t))
  w <- anchos_tabla[[k]]; txt <- texto_tabla[[k]]
  stopifnot(ncol(d)==length(w),sum(w)==100)
  linea <- function(x) paste0('| ',paste(celda(x),collapse=' | '),' |')
  sep <- vapply(seq_along(w),function(i) {
    guion <- strrep('-',w[i]-1L)
    if(i %in% txt) paste0(':',guion) else paste0(guion,':')
  },character(1))
  filas <- vapply(seq_len(nrow(d)),function(i) linea(unlist(d[i,,drop=FALSE],use.names=FALSE)),character(1))
  c(linea(names(d)),paste0('|',paste(sep,collapse='|'),'|'),filas,'')
}
cuadro <- function(t,d,nota='Fuente: cálculos propios con los resultados agregados de los scripts 07–12.') {
  extra <- if(startsWith(t,'Tabla 9.')) c('OR = razón de momios; educación básica es la categoría de referencia.','') else character()
  c('',paste0('**',t,'**'),'',extra,kt(d,t),paste0('*',nota,'*'),'')
}
figuras <- c('intensidad_turistica_provincial.png','empleo_provincial_ic95.png',
 'asociacion_turismo_empleo.png','empleo_intensidad_ic95.png','empleo_educacion.png',
 'efectos_marginales_10.png','robustez_modelos_11.png','influencia_provincial_11.png',
 'inferencia_modelo_principal.png','sensibilidad_pichincha_galapagos.png')
stopifnot(all(file.exists(file.path('resultados/graficos/finales',figuras))))
numero_figura <- 0L
fig <- function(i,t) {
  numero_figura <<- numero_figura + 1L
  c('',paste0('![Figura ',numero_figura,'. ',t,'](../resultados/graficos/finales/',figuras[i],'){width=100%}'),'')
}
modelo <- c(M1='Logit simple',M2='Logit ajustado',M3='Probit ajustado',M4='Lineal ajustado')
metodos <- c(Taylor_ENEMDU='Taylor ENEMDU',HC1_provincia='HC1 provincial','CV3J provincial'='Jackknife provincial','CR2 linealizado - Satterthwaite'='CR2 linealizado')
principal <- rob[rob$escenario=='Principal: 24 provincias',]; stopifnot(nrow(principal)==1)
resultados <- c('# Resultados','',
 '## Empleo adecuado y características individuales','',
 sprintf('De los %s registros de ocupados, la proporción ponderada de empleo adecuado es %s %% (IC 95 %% Taylor: %s–%s %%). El denominador corresponde a la población ocupada, no a toda la PEA.',num(nac$observaciones),f(nac$porcentaje),f(nac$limite_inferior),f(nac$limite_superior)),
 cuadro('Tabla 1. Empleo adecuado nacional',data.frame(N=num(nac$observaciones),`Porcentaje`=f(nac$porcentaje),`EE (pp)`=f(nac$error_estandar_pp),`IC 95 %`=paste(f(nac$limite_inferior),f(nac$limite_superior),sep=' a '),check.names=FALSE)),
 cuadro('Tabla 2. Descriptivos individuales',data.frame(Variable=desc$variable,N=num(desc$observaciones),`Media ponderada`=f(desc$media_ponderada,3),`DE ponderada`=f(desc$desviacion_ponderada,3),check.names=FALSE),'Las variables binarias se expresan como proporciones; la intensidad se expresa por 10.000 habitantes.'),
 cuadro('Tabla 3. Empleo adecuado por características',data.frame(Variable=car$variable,Categoría=car$categoria,N=num(car$observaciones),`Empleo adecuado (%)`=f(car$porcentaje_empleo_adecuado),`IC 95 %`=paste(f(car$limite_inferior),f(car$limite_superior),sep=' a '),check.names=FALSE)),
 fig(5,'Empleo adecuado por nivel educativo'),
 '## Diferencias provinciales','',
 cuadro('Tabla 4. Intensidad turística y empleo adecuado por provincia',data.frame(Provincia=prov$provincia,Registros=num(prov$registros_id_ratificado),`Por 10.000 hab.`=f(prov$intensidad_turistica),`Empleo adecuado (%)`=f(prov$porcentaje),N=num(prov$observaciones),check.names=FALSE)),
 fig(1,'Intensidad de oferta turística registrada por provincia'),fig(2,'Empleo adecuado provincial e intervalos de confianza'),
 cuadro('Tabla 5. Correlación provincial sin ponderación por población',data.frame(Método=cor$metodo,Provincias=cor$provincias,Correlación=f(cor$correlacion,3))),
 'La comparación descriptiva es ecológica y no equivale al modelo individual ajustado. La correlación cambia sustancialmente al excluir Galápagos.',
 fig(3,'Asociación descriptiva provincial'),fig(4,'Empleo adecuado según nivel de intensidad turística'),
 '## Modelos econométricos','',
 sprintf('El Logit ajustado presenta un coeficiente de %s y un AME de %s puntos porcentuales (IC 95 %% HC1: %s a %s). La estimación describe una asociación condicional positiva, no un aumento causal de la probabilidad.',f(principal$coeficiente,4),f(principal$efecto_marginal_pp),f(principal$marginal_inferior_pp),f(principal$marginal_superior_pp)),
 cuadro('Tabla 6. Coeficiente turístico por modelo y método de inferencia',data.frame(Modelo=unname(modelo[mod$modelo]),Inferencia=unname(metodos[mod$inferencia]),Coeficiente=f(mod$coeficiente,4),EE=f(mod$error_estandar,4),p=pv(mod$p_valor),`AME (pp)`=f(mod$efecto_marginal_pp),`IC AME 95 %`=paste(f(mod$limite_inferior_pp),f(mod$limite_superior_pp),sep=' a '),check.names=FALSE),'Los coeficientes Logit, Probit y lineal tienen escalas distintas. Coef. = coeficiente; EE = error estándar; AME = efecto marginal promedio; pp = puntos porcentuales; IC = intervalo de confianza.'),
 fig(6,'Efectos marginales promedio por especificación'),
 '## Robustez e influencia provincial','',
 cuadro('Tabla 7. Sensibilidad de la estimación turística',data.frame(Escenario=rob$escenario,N=num(rob$observaciones),Coeficiente=f(rob$coeficiente,4),p=pv(rob$p_valor),`AME (pp)`=f(rob$efecto_marginal_pp),`IC AME 95 %`=paste(f(rob$marginal_inferior_pp),f(rob$marginal_superior_pp),sep=' a '),check.names=FALSE),'Inferencia HC1 provincial. Cada indicador alternativo tiene su propia escala; los AME de submuestras se promedian sobre sus propios ocupados.'),
 fig(7,'Robustez del modelo Logit ajustado'),fig(8,'Influencia de cada provincia'),fig(10,'Sensibilidad a Pichincha y Galápagos'),
 cuadro('Tabla 8. Inferencia del coeficiente principal',data.frame(Método=unname(metodos[inf$inferencia]),Coeficiente=f(inf$coeficiente,4),EE=f(inf$error_estandar,4),gl=ifelse(inf$inferencia==cr2_nombre,f(inf$gl,3),formatC(inf$gl,format="f",digits=0)),p=pv(inf$p_valor),`IC 95 %`=paste(f(inf$limite_inferior,4),f(inf$limite_superior,4),sep=' a '),check.names=FALSE),'Fuente: scripts 07–12 y auditorías 38B-2 a 39. CR2 linealizado usa grados de libertad de Satterthwaite y corresponde solo al coeficiente. Los métodos se reportan por separado.'),
 fig(9,'Comparación de métodos de inferencia'),
 sprintf('CR2 linealizado arroja p = %s y el jackknife p = %s. Al excluir Pichincha, el AME disminuye a %s pp y el valor p del coeficiente es %s. Los 24 modelos de exclusión conservan el signo positivo, pero el resultado no es significativo bajo todos los métodos ni todas las mediciones.',pv(cr2$p_valor),pv(res$p_jackknife),f(res$ame_sin_pichincha_pp),pv(res$p_sin_pichincha)), '',
 sprintf('CR2 linealizado: EE = %s; gl = %s; IC 95 %% del coeficiente = [%s; %s]. No se rechaza la hipótesis nula al 5 %% con CR2 ni jackknife. El valor p de CR2 no corresponde al AME.',f(cr2$error_estandar,6),f(cr2$gl,3),f(cr2$limite_inferior,4),f(cr2$limite_superior,4)), '',
 '## Información complementaria','',
 cuadro('Tabla 9. Coeficientes completos del Logit ajustado (HC1)',local({z<-coef[coef$modelo=='M2' & coef$inferencia=='HC1_provincia',];data.frame(Término=z$termino,Coeficiente=f(z$coeficiente,4),EE=f(z$error_estandar,4),p=pv(z$p_valor),`Razón de momios`=f(z$odds_ratio,4),check.names=FALSE)})),
 cuadro('Tabla 10. Exclusiones provinciales',data.frame(Provincia=loo$provincia_excluida,Coeficiente=f(loo$coeficiente,4),p=pv(loo$p_valor),`AME (pp)`=f(loo$efecto_marginal_pp),check.names=FALSE)),
 cuadro('Tabla 11. Diagnósticos de ajuste',data.frame(Modelo=unname(modelo[diag$modelo]),`Brier ponderado`=f(diag$brier_ponderado,4),`Predicciones fuera de [0,1]`=num(diag$predicciones_fuera_01),check.names=FALSE),'Diagnósticos dentro de la muestra; no son evidencia de desempeño predictivo externo.'))
concl <- c('# Conclusiones y recomendaciones','',
 sprintf('La intensidad de oferta turística registrada presenta una asociación positiva con el empleo adecuado en el Logit ajustado (AME: %s pp). No obstante, la significancia al 5 %% no se mantiene con CR2 linealizado ni con jackknife provincial para el coeficiente, ni en las sensibilidades HC1 al excluir Pichincha o utilizar exclusivamente el alojamiento. La evidencia no permite establecer una relación causal.',f(res$ame_principal_pp)),'',
 'La oferta turística es territorial y sectorialmente heterogénea. La comparación de resultados requiere reconocer que el empleo adecuado es una aproximación parcial a la calidad laboral y que la muestra se refiere a los ocupados de todas las actividades económicas.','',
 'Se recomienda complementar la promoción turística con políticas de calidad laboral y evaluación diferenciada por territorio. Futuras investigaciones podrían incorporar indicadores de demanda por destino, información longitudinal, estructura productiva provincial y medidas más amplias de condiciones de trabajo.','',
 'La concordancia poblacional oficial quedó verificada. Persisten la fecha efectiva de extracción del catastro, la lectura integral de los artículos, la verificación de permisos de redistribución y la reproducción en otro equipo. CR2 linealizado se obtuvo para el coeficiente; no se dispone de CR2 directo equivalente del GLM ni de CR2 o jackknife para el AME.','')
refs <- c('# Referencias {-}','','::: {#refs}',':::','')
# 4. Verificar claves y preparar configuracion de libro.

# 40E4A: correcciones editoriales
pares_marco_40e4 <- c(`@quintana2024 analiza` = "@quintana2024 analizan", `@gordillo2023 aborda` = "@gordillo2023 abordan", 
`@ribeiro2024 vincula` = "@ribeiro2024 vinculan", `@reinoso2025 contextualiza` = "@reinoso2025 contextualizan", 
`@lopez2024 describe` = "@lopez2024 describen", `@roque2026 relaciona indicadores turísticos con el PIB real y reconoce` = "@roque2026 relacionan indicadores turísticos con el PIB real y reconocen", 
`@burbano2021 examina` = "@burbano2021 examinan", `@aucancela2025 estudia` = "@aucancela2025 estudian", 
`@castro2024 describe` = "@castro2024 describen", `@alpes_empleo examina` = "@alpes_empleo examinan", 
`@grecia_regional estudia` = "@grecia_regional estudian", `@pena2020 examina los ODS 5 y 8 en la Unión Europea y documenta` = "@pena2020 examinan los ODS 5 y 8 en la Unión Europea y documentan", 
`@rimini_temporales estudia` = "@rimini_temporales estudian", 
`@subsectores_ingresos examina` = "@subsectores_ingresos examinan", 
`@alcivar2020 documenta` = "@alcivar2020 documentan", `@atraccion_hotel encuentra` = "@atraccion_hotel encuentran", 
`@calidad_desempaquetada distingue` = "@calidad_desempaquetada distinguen", 
`@cruceros_calidad reporta` = "@cruceros_calidad reportan", `@carriel_informalidad reporta` = "@carriel_informalidad reportan", 
`@hernandez_genero estudia indicadores agregados de igualdad de género en Sudamérica y encuentra` = "@hernandez_genero estudian indicadores agregados de igualdad de género en Sudamérica y encuentran", 
`@linthon2024 muestra` = "@linthon2024 muestran", `@casado2016 relaciona` = "@casado2016 relacionan", 
`@genero_indice identifica` = "@genero_indice identifican", `@sudamerica_mujeres analiza` = "@sudamerica_mujeres analizan", 
`@vera2026 estudia` = "@vera2026 estudian", `@genero_salarios2023 examina mediante PLS-SEM la relación de los salarios con el capital humano, las condiciones laborales y el mercado, y reporta` = "@genero_salarios2023 examinan mediante PLS-SEM la relación de los salarios con el capital humano, las condiciones laborales y el mercado, y reportan", 
`@brecha_distribucion muestra` = "@brecha_distribucion muestran", 
`@cuenca_alojamiento identifica` = "@cuenca_alojamiento identifican", 
`@brasil_genero documenta` = "@brasil_genero documentan", `@bulchand_calidad resulta especialmente próximo por su análisis regional de calidad laboral, aunque utiliza` = "@bulchand_calidad resultan especialmente próximos por su análisis regional de calidad laboral, aunque utilizan"
)
pares_disc_40e4 <- c(`@burbano2021 documenta` = "@burbano2021 documentan")
for(i in seq_along(pares_marco_40e4)) {
  marco <- reemplazar_28e(marco, names(pares_marco_40e4)[i], unname(pares_marco_40e4[i]))
}
for(i in seq_along(pares_disc_40e4)) {
  disc <- reemplazar_28e(disc, names(pares_disc_40e4)[i], unname(pares_disc_40e4[i]))
}
bib <- reemplazar_28e(bib, 'k- -prototypess', 'k-prototypes')

archivos <- list(index.qmd=index,'capitulos/introduccion.qmd'=intro,
 'capitulos/marco_teorico.qmd'=marco,'capitulos/metodologia.qmd'=metod,
 'capitulos/resultados.qmd'=resultados,'capitulos/discusion.qmd'=disc,
 'capitulos/conclusiones.qmd'=concl,references.qmd=refs,references.bib=bib)
claves <- unique(sub('^@','',unlist(regmatches(unlist(archivos[grepl('qmd$',names(archivos))]),
 gregexpr('@[[:alnum:]_]+',unlist(archivos[grepl('qmd$',names(archivos))]))))))
cb <- sub('^@[[:alpha:]]+\\{([^,]+),.*$','\\1',grep('^@[[:alpha:]]+\\{',bib,value=TRUE))
stopifnot(!anyDuplicated(cb),setequal(claves,cb),length(cb)==56)
old <- yaml::read_yaml('_quarto.yml')
autores <- old$book$author
if(is.null(autores)) autores <- c('Andy Lima','Isaac Guevara')
config <- list(project=list(type='book',`output-dir`='_book',`execute-dir`='project'),
 book=list(title='Intensidad turística y su relación con la calidad del empleo en Ecuador',
 author=autores,date='2026-12-01',chapters=names(archivos)[grepl('qmd$',names(archivos))]),
 lang='es',bibliography='references.bib',
 format=list(html=list(theme='cosmo',toc=TRUE),docx=list(toc=TRUE)),
 execute=list(echo=FALSE,warning=FALSE,message=FALSE))
archivos[['_quarto.yml']] <- strsplit(yaml::as.yaml(config),'\n',fixed=TRUE)[[1]]
# Booleanos YAML 1.2 para Quarto
archivos[['_quarto.yml']] <- sub(': yes$', ': true', archivos[['_quarto.yml']])
archivos[['_quarto.yml']] <- sub(': no$', ': false', archivos[['_quarto.yml']])
# 5. Respaldar y escribir solo despues de validar.
respaldo <- file.path('respaldo',paste0('antes_14_',format(Sys.time(),'%Y%m%d_%H%M%S')))
stopifnot(!dir.exists(respaldo)); dir.create(respaldo,recursive=TRUE)
existentes <- names(archivos)[file.exists(names(archivos))]
for(p in existentes) {
 destino <- file.path(respaldo,p); dir.create(dirname(destino),recursive=TRUE,showWarnings=FALSE)
 stopifnot(file.copy(p,destino,overwrite=FALSE))
}
for(p in names(archivos)) {
 dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE)
 writeLines(enc2utf8(archivos[[p]]),p,useBytes=TRUE)
}
stopifnot(all(file.exists(names(archivos))),all(file.info(names(archivos))$size>0))
dir.create('resultados/auditoria',recursive=TRUE,showWarnings=FALSE)
write.csv(data.frame(archivo=names(archivos),bytes=file.info(names(archivos))$size,
 respaldado=names(archivos) %in% existentes), 'resultados/auditoria/salidas_script_14.csv',row.names=FALSE)
writeLines(c('# Integración Quarto',paste('Respaldo:',respaldo),
 '8 archivos QMD, 56 referencias (50 temáticas, 2 metodológicas, 4 fuentes oficiales).',
 'Los otros candidatos se conservan en la matriz 13G. El documento es una versión de revisión, no una verificación integral.',
 'Los resultados se generan a partir de CSV; repetir script 14 si se actualizan las tablas o borradores.',
 'Se configura HTML y DOCX. El PDF original queda respaldado y no se renderiza en esta etapa.',
 'Se incorporan las auditorías 34B–39 y la tabla de cuatro métodos de inferencia mediante el script 40. Pendiente: nuevo render, revisión visual, fecha efectiva del catastro, lectura integral, permisos de datos y reproducción ampliada.'),
 'documentacion/integracion_quarto_14.md',useBytes=TRUE)
cat('\nSCRIPT 14 COMPLETADO: CAPITULOS INTEGRADOS\n')
cat('Respaldo:',respaldo,'\nReferencias citadas:',length(cb),'\n')
print(data.frame(archivo=names(archivos),bytes=file.info(names(archivos))$size),row.names=FALSE)
cat('RENDER PENDIENTE: ejecutar quarto render\n')
})
