# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# SCRIPT 13D: CONTRASTE EDITORIAL Y PRIMER BORRADOR DE DISCUSION
# Ejecutar desde la raiz. No instala paquetes ni modifica capitulos.
stopifnot(file.exists('_quarto.yml'))
for (p in c('documentacion','documentacion/borradores','resultados/auditoria')) {
  dir.create(p, recursive=TRUE, showWarnings=FALSE)
}
leer <- function(p) {
  stopifnot(file.exists(p), file.info(p)$size>0)
  read.csv(p, stringsAsFactors=FALSE, fileEncoding='UTF-8', na.strings='', check.names=FALSE)
}
matriz <- leer('documentacion/matriz_candidatas_13c.csv')
metas <- leer('documentacion/metadatos_nuevos_13c.csv')
res <- leer('resultados/tablas/finales/resumen_resultados.csv')
rob <- leer('resultados/tablas/finales/T08_robustez.csv')
inf <- leer('resultados/tablas/finales/T10_inferencia_modelo_principal.csv')
stopifnot(nrow(matriz)==60, nrow(metas)==39, nrow(res)==1,
          nrow(rob)==10, nrow(inf)==3, !anyDuplicated(matriz$clave),
          sum(matriz$tipo=='article' & matriz$eje!='Metodologia')==50)
# 1. Correcciones manuales fundamentadas en fichas editoriales.
# Conservar los metadatos automaticos de 13C como evidencia de auditoria.
corregir <- function(clave, autores, anio, titulo, publicacion, url,
                     volumen='', numero='', paginas='', estado='Ficha editorial contrastada') {
  i <- match(clave, matriz$clave)
  stopifnot(!is.na(i))
  valores <- list(autores=autores,anio=anio,titulo=titulo,publicacion=publicacion,
                  url=url,volumen=volumen,numero=numero,paginas=paginas,
                  estado_metadatos_13c=estado)
  for (k in names(valores)) matriz[i,k] <<- valores[[k]]
}
corregir('carriel_informalidad', 'Carriel, Viviana and Mendoza, César Andrés and Mendieta, Rodrigo and Bravo, Sofía',
         2024, 'Job quality in the shadow of informality: the mediating role of education. A regional analysis in Ecuador between 2014 to 2019',
         'Investigaciones Regionales - Journal of Regional Research',
         'https://investigacionesregionales.org/es/article/job-quality-in-the-shadow-of-informality-the-mediating-role-of-education-a-regional-analysis-in-ecuador-between-2014-to-2019/',
         numero='64', paginas='129--148',
         estado='Ficha editorial contrastada; año 2024 provisional, revisar fecha definitiva del número 64')
corregir('pozo2026','Pozo Fonseca, Juan Carlos',2026,
         'Segmentación del empleo en Ecuador con variables sociodemográficas: evidencia desde k- -prototypess',
         'Cuestiones Económicas',
         'https://estudioseconomicos.bce.fin.ec/index.php/RevistaCE/article/view/543',
         volumen='36',numero='1')
corregir('hernandez_genero','Hernández-Medina, Patricia and Valencia Velasco, Boris',2024,
         '¿Puede el turismo contribuir con la igualdad de género? Evidencia en países suramericanos',
         'Investigaciones Turísticas',
         'https://investigacionesturisticas.ua.es/article/view/25793',numero='28',paginas='64--82')
corregir('bulchand_calidad','Melián-González, Santiago and Bulchand-Gidumal, Jacques',2025,
         'Is tourism development associated with employment of low quality?', 'Tourism Review',
         'https://www.emerald.com/tr/article/80/7/1321/1256862/Is-tourism-development-associated-with-employment',
         volumen='80',numero='7',paginas='1321--1334')
# 2. Registro de evidencia efectivamente consultada (resumen editorial).
# No se afirma lectura integral ni se incorporan resultados no comprobados.
evidencia <- data.frame(
  clave=c('carriel_informalidad','pozo2026','hernandez_genero','bulchand_calidad',
          'melian2025','nguyen2025','gordillo2023','quintana2024','marquez2024'),
  fuente=c(
    'https://investigacionesregionales.org/es/article/job-quality-in-the-shadow-of-informality-the-mediating-role-of-education-a-regional-analysis-in-ecuador-between-2014-to-2019/',
    'https://estudioseconomicos.bce.fin.ec/index.php/RevistaCE/article/view/543',
    'https://investigacionesturisticas.ua.es/article/view/25793',
    'https://www.emerald.com/tr/article/80/7/1321/1256862/Is-tourism-development-associated-with-employment',
    'https://ojsull.webs.ull.es/index.php/Revista/es/article/view/4006',
    'https://www.emerald.com/jed/article/27/1/22/1239738/Tourism-and-contribution-to-employment-global',
    'https://www.inderscience.com/info/e_inarticle.php?artid=132227',
    'https://www.dominiodelasciencias.com/ojs/index.php/es/article/view/3935',
    'https://est.cmq.edu.mx/index.php/est/article/view/2018'),
  metodo=c('ENEMDU; regresiones agrupadas, panel y rezago espacial',
           'ENEMDU 2024; agrupación k-prototypes',
           'Panel de 10 países sudamericanos, 2006-2019',
           'Encuesta Europea de Condiciones de Trabajo, 2015 y 2021; análisis regional',
           'Datos de empleo europeo, ONET y Encuesta Europea de Condiciones de Trabajo',
           'Panel de 148 economías, 2002-2017',
           'Análisis crítico del discurso de política turística',
           'Análisis cuantitativo del empleo turístico 2021-2023',
           'Revisión conceptual y propuesta de operacionalización'),
  hallazgo=c('La informalidad se relaciona negativamente con la calidad del empleo; la mediación educativa no se confirma a escala regional.',
             'Identifica perfiles laborales heterogéneos por edad, informalidad y protección social.',
             'Los autores reportan una relación positiva entre ingresos turísticos internacionales e igualdad de género.',
             'No encuentra una asociación entre desarrollo turístico y calidad laboral regional; identifica diferencias por régimen institucional.',
             'Encuentra baja calidad laboral en alojamiento y alimentación, pero no en agencias de viajes y operadores turísticos.',
             'Reporta asociaciones positivas del consumo e inversión turística con el empleo y destaca la calidad institucional.',
             'Identifica desafíos para la incorporación efectiva del trabajo decente en la política turística ecuatoriana.',
             'Examina la evolución del empleo turístico ecuatoriano tras la pandemia; no se extraen cifras sin revisar el texto completo.',
             'Propone analizar las condiciones de trabajo turístico en América Latina con dimensiones que exceden la cantidad de empleo.'),
  limite=c('Índice de calidad diferente al empleo adecuado; discrepancia de año y periodo de datos entre fichas, revisar texto.',
           'No estima turismo ni el Logit de esta investigación.',
           'Igualdad de género agregada no equivale a empleo adecuado individual.',
           'Indicadores subjetivos y contexto europeo; no extrapolar magnitudes a Ecuador.',
           'Calidad de puestos turísticos en Europa; nuestro indicador mide oferta provincial y todos los ocupados.',
           'Empleo agregado internacional; no estima empleo adecuado individual.',
           'Análisis de políticas, no estimación individual de probabilidades.',
           'Empleo sectorial y periodo distintos; no extrapolar a empleo adecuado nacional.',
           'Propuesta conceptual; no prueba la asociación estimada en Ecuador.'),
  alcance='Resumen/ficha editorial; no lectura integral',
  seccion='Resumen', fecha_revision='2026-12-01',stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(evidencia$clave),all(evidencia$clave %in% matriz$clave))
matriz$revision_contenido <- 'Pendiente de contraste de contenido'
matriz$fuente_evidencia <- NA_character_
matriz$fecha_revision_contenido <- NA_character_
for(i in seq_len(nrow(evidencia))) {
  j <- match(evidencia$clave[i],matriz$clave)
  matriz$metodo[j] <- evidencia$metodo[i]
  matriz$aporte[j] <- evidencia$hallazgo[i]
  matriz$limite[j] <- evidencia$limite[i]
  matriz$revision_contenido[j] <- evidencia$alcance[i]
  matriz$fuente_evidencia[j] <- evidencia$fuente[i]
  matriz$fecha_revision_contenido[j] <- evidencia$fecha_revision[i]
  matriz$afirmacion_validada[j] <- 'Contraste preliminar del resumen; verificar alcance en texto completo'
  matriz$pagina_o_seccion[j] <- evidencia$seccion[i]
  matriz$decision[j] <- 'Usar provisionalmente para el argumento limitado del borrador'
}
# Se mantiene intacta la columna texto_completo_revisado de 13C.
write.csv(evidencia,'documentacion/evidencia_editorial_13d.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
write.csv(matriz,'documentacion/matriz_revision_13d.csv',row.names=FALSE,fileEncoding='UTF-8',na='')
# 3. Bibliografia del borrador: solo fuentes con argumentos contrastados.
seleccion <- matriz[match(evidencia$clave,matriz$clave),]
stopifnot(all(!is.na(seleccion$autores)),all(nzchar(seleccion$autores)),
          all(!is.na(seleccion$anio)),all(!is.na(seleccion$titulo)),
          all(!is.na(seleccion$publicacion)))
limpiar <- function(x) if(is.na(x)) '' else as.character(x)
entradas <- vapply(seq_len(nrow(seleccion)),function(i){
  a <- seleccion[i,]
  campos <- c(author=a$autores,title=paste0('{',a$titulo,'}'),year=a$anio,
              journal=a$publicacion,volume=a$volumen,number=a$numero,pages=a$paginas,
              doi=a$doi,url=a$url)
  campos <- vapply(campos,limpiar,character(1)); campos <- campos[nzchar(campos)]
  paste0('@article{',a$clave,',\n  ',paste(paste0(names(campos),' = {',campos,'}'),collapse=',\n  '),'\n}')
},character(1))
carpeta <- 'documentacion/borradores'
escribir <- function(x,nombre) writeLines(enc2utf8(x),file.path(carpeta,nombre),useBytes=TRUE)
escribir(c('% Bibliografia provisional: evidencia de resumen, no lectura integral.',entradas),'referencias_13d.bib')
# 4. Primer borrador del marco teorico: separado del original.
marco <- c(
 '---','title: "Marco teórico — borrador de revisión"','lang: es',
 'bibliography: referencias_13d.bib','---','',
 '# Turismo, territorio y mercado laboral','',
 'La oferta turística puede contribuir a ampliar la demanda de trabajo mediante actividades de alojamiento, alimentación, transporte y servicios relacionados. Sin embargo, la expansión de las oportunidades de empleo no implica necesariamente mejoras en las condiciones de contratación, remuneración o protección laboral. El análisis de 148 economías de @nguyen2025 vincula el consumo y la inversión turística con el empleo agregado, y destaca el papel del entorno institucional. Su resultado no permite inferir directamente la probabilidad individual de empleo adecuado en Ecuador.','',
 'En Ecuador, @quintana2024 analiza el empleo turístico durante la recuperación posterior a la pandemia. Este antecedente permite situar la evolución del sector, mientras que @gordillo2023 aborda la relación entre política turística y trabajo decente. La distinción entre volumen de empleo y condiciones laborales es central para evaluar el desarrollo territorial.','',
 '# Calidad del empleo y heterogeneidad sectorial','',
 'La calidad laboral es multidimensional: incluye remuneración, jornada, estabilidad, protección social y condiciones de trabajo. @marquez2024 plantea una propuesta conceptual para estudiar las condiciones de trabajo del turismo en América Latina. En Europa, @melian2025 identifica diferencias de calidad entre actividades de alojamiento, alimentación y servicios de intermediación turística. Por ello, no es apropiado considerar todas las actividades turísticas como homogéneas.','',
 'La variable dependiente de este estudio es una aproximación parcial: distingue el empleo adecuado/pleno de los demás empleos entre las personas ocupadas de 15 años o más. No constituye un índice exhaustivo de trabajo decente ni una medida exclusiva de la calidad del empleo turístico.','',
 '# Factores individuales y diferencias territoriales','',
 'La informalidad y las características estructurales del mercado de trabajo son relevantes en Ecuador. @carriel_informalidad reporta una asociación negativa entre informalidad y calidad laboral en su análisis regional. @pozo2026 documenta heterogeneidad de perfiles laborales mediante datos de la ENEMDU 2024. Estas investigaciones justifican considerar características individuales, pero no prueban la asociación territorial estimada en el presente trabajo.','',
 'El género constituye otra dimensión de análisis. @hernandez_genero estudia indicadores agregados de igualdad de género en Sudamérica y encuentra una relación positiva con los ingresos turísticos internacionales. Ese resultado no es equivalente a la probabilidad individual de empleo adecuado y no permite atribuir a la oferta turística las brechas laborales por sexo observadas en Ecuador.','',
 '# Brecha de investigación y planteamiento','',
 'La literatura consultada combina medidas agregadas de empleo, estudios de condiciones laborales dentro del sector y análisis territoriales. @bulchand_calidad resulta especialmente próximo por su análisis regional de calidad laboral, aunque utiliza indicadores subjetivos europeos. El aporte específico del presente estudio consiste en vincular una medida provincial de intensidad de oferta turística registrada con el empleo adecuado individual en las 24 provincias ecuatorianas, usando ENEMDU anual 2025, ponderación y controles sociodemográficos.','',
 'Se plantea evaluar una asociación, no identificar un efecto causal. La medición transversal no permite observar crecimiento turístico ni descartar factores territoriales omitidos. La revisión disponible no autoriza afirmar que no existan otros trabajos con una estrategia similar.','',
 '::: {.callout-note}','Borrador de nueve fuentes contrastadas por resumen o ficha editorial. Completar la revisión de las 50 candidatas temáticas, la verificación de textos completos y la fecha definitiva de Carriel et al. antes de entregar.',':::')
escribir(marco,'marco_teorico_13d.qmd')
# 5. Discusion basada en resultados guardados, sin reestimar ni inventar cifras.
fmt <- function(x,d=2) formatC(x,format='f',digits=d,decimal.mark=',')
principal <- rob[rob$escenario=='Principal: 24 provincias',]
aloj <- rob[rob$escenario=='Alojamiento ratificado',]
stopifnot(nrow(principal)==1,nrow(aloj)==1,abs(principal$coeficiente-res$coef_principal)<1e-5)
disc <- c(
 '---','title: "Discusión de resultados — borrador de revisión"','lang: es',
 'bibliography: referencias_13d.bib','---','',
 '# Asociación entre oferta turística y empleo adecuado','',
 sprintf('La muestra comprende %s registros de personas ocupadas en %s provincias. El porcentaje ponderado de empleo adecuado es %s %%. En el Logit ajustado, una unidad adicional del índice turístico se asocia con una derivada promedio de %s puntos porcentuales en la probabilidad de empleo adecuado. El coeficiente es %s y su valor p HC1 provincial es %s.',
         format(res$observaciones,big.mark='.',scientific=FALSE,trim=TRUE),res$provincias,
         fmt(res$empleo_adecuado_pct),fmt(res$ame_principal_pp),fmt(res$coef_principal,4),fmt(res$p_HC1,6)),'',
 'La dirección positiva es compatible con el papel del turismo en la generación de empleo descrito por @nguyen2025. No obstante, esa comparación es conceptual: el empleo agregado internacional y el empleo adecuado individual son resultados distintos. El antecedente ecuatoriano de @quintana2024 aporta contexto sectorial, pero no valida la magnitud de nuestro coeficiente.','',
 '# Heterogeneidad de la oferta turística','',
 sprintf('Al utilizar alojamiento ratificado, la estimación marginal disminuye a %s puntos porcentuales y el valor p del coeficiente es %s. Por tanto, la asociación no se mantiene con la misma fuerza bajo todas las mediciones.',fmt(aloj$efecto_marginal_pp),fmt(aloj$p_valor,6)),'',
 'La heterogeneidad entre actividades documentada por @melian2025 permite plantear una explicación posible. La composición de la oferta turística puede importar tanto como su volumen; sin embargo, nuestro diseño no identifica ese mecanismo ni mide directamente la calidad del empleo de los trabajadores del alojamiento.','',
 '# Sensibilidad territorial e incertidumbre estadística','',
 sprintf('Al excluir Galápagos, la derivada promedio es %s puntos porcentuales. Al excluir Pichincha, disminuye a %s puntos porcentuales (p del coeficiente = %s). Las 24 exclusiones individuales conservan el signo positivo, pero la inferencia HC1 es significativa en %s de ellas.',
         fmt(res$ame_sin_galapagos_pp),fmt(res$ame_sin_pichincha_pp),fmt(res$p_sin_pichincha,6),res$exclusiones_significativas_HC1),'',
 sprintf('La inferencia jackknife provincial arroja un valor p de %s para el coeficiente del modelo principal. No se rechaza la hipótesis nula al 5 %% con este método. La incertidumbre debe interpretarse considerando que el indicador turístico solo varía entre 24 provincias y que Pichincha tiene influencia elevada.',fmt(res$p_jackknife,6)),'',
 'Este resultado es compatible con la necesidad de cautela planteada por @bulchand_calidad, quienes no encuentran una relación entre desarrollo turístico y calidad laboral regional en Europa. Las diferencias de contexto, indicadores e instituciones impiden comparar directamente las magnitudes. En Ecuador, @carriel_informalidad y @pozo2026 aportan razones para considerar factores estructurales que pueden coexistir con la oferta turística.','',
 '# Alcance de los hallazgos e implicaciones','',
 'Los resultados sugieren una asociación positiva, pero su significancia es sensible a la medición, la composición territorial y el método de inferencia. La recomendación de política no debe consistir simplemente en aumentar registros turísticos: la generación de empleo debe complementarse con condiciones laborales adecuadas y evaluación territorial, en línea con el enfoque de trabajo decente discutido por @gordillo2023 y las dimensiones laborales propuestas por @marquez2024.','',
 paste0('La prueba CR2 permanece registrada como ',res$estado_CR2,'. No se dispone de un resultado CR2 que permita sustentar inferencias adicionales.'),'',
 'Los intervalos Taylor, HC1 provincial y jackknife se reportan por separado. El estudio no identifica causalidad, no mide el crecimiento temporal del turismo y no controla todas las características provinciales. Las conclusiones deben mantener estas limitaciones.','',
 '::: {.callout-note}','Borrador preliminar. Las citas respaldan afirmaciones limitadas al resumen consultado; falta completar la revisión integral de las publicaciones y la auditoría documental.',':::')
escribir(disc,'discusion_13d.qmd')
# 6. Auditoria: nunca convertir candidatos en lecturas completas.
resumen <- data.frame(publicaciones=nrow(matriz),
  articulos_tematicos=sum(matriz$tipo=='article' & matriz$eje!='Metodologia'),
  articulos_metodologicos=sum(matriz$tipo=='article' & matriz$eje=='Metodologia'),
  referencias_pendientes_con_ficha_localizada=3L,
  referencias_con_resumen_contrastado=nrow(evidencia),
  tematicos_pendientes_contraste_contenido=sum(matriz$tipo=='article' & matriz$eje!='Metodologia' & !matriz$clave %in% evidencia$clave),
  lecturas_integrales_confirmadas=sum(matriz$texto_completo_revisado=='Si',na.rm=TRUE))
write.csv(resumen,'resultados/auditoria/resumen_bibliografico_13d.csv',row.names=FALSE)
# Citas de los borradores deben existir en la bibliografia del borrador.
claves_texto <- unique(unlist(regmatches(c(marco,disc),gregexpr('@[[:alnum:]_]+',c(marco,disc)))))
stopifnot(all(sub('^@','',claves_texto) %in% seleccion$clave))
salidas <- c('documentacion/evidencia_editorial_13d.csv','documentacion/matriz_revision_13d.csv',
             file.path(carpeta,c('referencias_13d.bib','marco_teorico_13d.qmd','discusion_13d.qmd')),
             'resultados/auditoria/resumen_bibliografico_13d.csv')
stopifnot(all(file.exists(salidas)),all(file.info(salidas)$size>0))
print(resumen,row.names=FALSE)
print(data.frame(archivo=salidas,bytes=file.info(salidas)$size),row.names=FALSE)
cat('\nSCRIPT 13D: CONTRASTE EDITORIAL Y BORRADORES COMPLETADOS\n')
cat('REVISION INTEGRAL DE LOS 50 ARTICULOS PENDIENTE\n')
cat('CAPITULOS ORIGINALES Y BASES SIN MODIFICACIONES\n')
