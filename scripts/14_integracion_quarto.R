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
mat <- read.csv('documentacion/matriz_revision_13g.csv',stringsAsFactors=FALSE,
                fileEncoding='UTF-8',na.strings='')
ev <- read.csv('documentacion/evidencia_13g.csv',stringsAsFactors=FALSE,fileEncoding='UTF-8')
stopifnot(nrow(res)==1,nrow(nac)==1,nrow(prov)==24,nrow(mod)==8,nrow(rob)==10,
          nrow(loo)==24,nrow(inf)==3,nrow(mat)==60,nrow(ev)==50,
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
# 2. Introduccion y metodologia coherentes con el diseno transversal.
index <- c('# Presentación {-}','',
 'Universidad Nacional de Loja — Carrera de Economía.','',
 'Investigación sobre la asociación entre intensidad de oferta turística registrada y empleo adecuado en Ecuador, con datos laborales de 2025.','',
 'Versión integrada para revisión académica. El análisis es asociativo y el contraste de literatura es parcial. Las limitaciones y los pendientes documentales se mantienen explícitos.','')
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
 'La población provincial se obtuvo de las proyecciones del INEC [@inec_poblacion] mediante pobecu 0.3.1. Se usa 2024 como denominador principal y 2025 como sensibilidad. La fecha de corte efectiva del catastro y la concordancia completa con el archivo oficial de proyecciones permanecen pendientes de verificación documental.','',
 'Las entradas internacionales por turismo del registro ESI 2025 [@inec_esi] se conservaron para auditoría complementaria. La provincia de la jefatura migratoria no identifica el destino turístico; además, solo 13 provincias registraron entradas bajo los filtros aplicados. Las 11 restantes se mantienen como no observadas, no se imputan como cero. ESI no integra el indicador principal.','',
 '## Variables','',
 'La variable dependiente toma valor 1 si la condición de actividad es empleo adecuado/pleno (condact = 1) y 0 para las demás categorías de ocupación (condact = 2 a 6). Es una aproximación a la calidad del empleo, no un índice multidimensional ni una medida exclusiva de trabajadores turísticos.','',
 'Para la provincia $p$, el indicador se construye como:','',
 '$$T_p = 10000\\frac{R_p}{P_{p,2024}},\\qquad Z_p=\\frac{\\ln(T_p)-\\overline{\\ln(T)}}{s_{\\ln(T)}}$$','',
 'donde $R_p$ es el número de registros ratificados distintos y $P_{p,2024}$ es la población proyectada. La media y desviación estándar se calculan dando igual peso a cada una de las 24 provincias. No mide crecimiento temporal, gasto ni llegadas de turistas.','',
 'Los controles son edad, edad al cuadrado, sexo femenino, residencia urbana y nivel educativo categórico (educación básica como referencia).','',
 '## Diseño muestral','',
 'Se construye el diseño de encuesta con UPM, estrato y factor de expansión fexp en la base completa (334.786 registros), y se obtiene el dominio de ocupados mediante subsetting del diseño. El diseño tiene 150 estratos, 7.780 UPM y 7.630 grados de libertad. No se aplica una división arbitraria de los pesos ni una corrección por población finita no documentada.','',
 '## Especificación econométrica','',
 'El Logit ajustado (M2) es la especificación principal:','',
 '$$\\Pr(Y_{ip}=1\\mid Z_p,X_i)=\\Lambda(\\alpha+\\beta Z_p+\\gamma^\\top X_i),\\qquad \\Lambda(t)=\\frac{1}{1+e^{-t}}$$','',
 'Se estima también un Logit sin controles (M1), un Probit ajustado (M3) y un modelo lineal de probabilidad ajustado (M4). No se incluyen efectos fijos provinciales porque absorberían el indicador turístico, constante dentro de cada provincia.','',
 'El efecto marginal promedio (AME) del Logit se calcula como una derivada local ponderada:','',
 '$$AME=100\\,\\hat\\beta\\frac{\\sum_i w_i\\hat p_i(1-\\hat p_i)}{\\sum_i w_i}$$','',
 'Se expresa en puntos porcentuales por unidad del índice estandarizado; no representa un cambio discreto exacto ni un efecto causal. Los intervalos de los AME se calculan mediante el método delta, condicional a los pesos y covariables observados.','',
 '## Inferencia y robustez','',
 'Se reportan por separado la varianza Taylor del diseño ENEMDU y la varianza HC1 agrupada por provincia con referencia t de 23 grados de libertad. La segunda considera la variación territorial de la exposición, pero no incorpora simultáneamente el diseño complejo. La literatura sobre inferencia agrupada motiva prestar atención al número de grupos y su influencia [@mackinnon_guia; @mackinnon_logit].','',
 'Se estiman seis indicadores alternativos, la exclusión de los ocupados no clasificados y 24 modelos que omiten una provincia a la vez, conservando la escala original del índice. Para el coeficiente principal se calcula la varianza jackknife provincial centrada en la media de los coeficientes de exclusión, con referencia t aproximada de 23 grados de libertad. No se estima AME jackknife. CR2 no se calculó por el límite de memoria.','',
 '## Limitaciones','',
 'La asociación puede estar influida por estructura productiva, ingreso territorial, urbanización y otras características provinciales omitidas. El diseño transversal no identifica dirección causal ni cambios en el tiempo. No se presenta la estrategia como prerregistrada.','')
# 3. Generar tablas Markdown a partir de CSV, sin copiar cifras manualmente.
f <- function(x,d=2) formatC(x,format='f',digits=d,decimal.mark=',')
num <- function(x) format(x,big.mark='.',decimal.mark=',',scientific=FALSE,trim=TRUE)
pv <- function(x) ifelse(x<.0001,'< 0,0001',f(x,4))
kt <- function(d) c(as.character(knitr::kable(d,format='pipe',row.names=FALSE)), '')
cuadro <- function(t,d,nota='Fuente: cálculos propios con los resultados agregados de los scripts 07–12.') c('',paste0('**',t,'**'),'',kt(d),paste0('*',nota,'*'),'')
figuras <- c('intensidad_turistica_provincial.png','empleo_provincial_ic95.png',
 'asociacion_turismo_empleo.png','empleo_intensidad_ic95.png','empleo_educacion.png',
 'efectos_marginales_10.png','robustez_modelos_11.png','influencia_provincial_11.png',
 'inferencia_modelo_principal.png','sensibilidad_pichincha_galapagos.png')
stopifnot(all(file.exists(file.path('resultados/graficos/finales',figuras))))
fig <- function(i,t) c('',paste0('![',t,'](../resultados/graficos/finales/',figuras[i],'){width=95%}'),'')
modelo <- c(M1='Logit simple',M2='Logit ajustado',M3='Probit ajustado',M4='Lineal ajustado')
metodos <- c(Taylor_ENEMDU='Taylor ENEMDU',HC1_provincia='HC1 provincial','CV3J provincial'='Jackknife provincial')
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
 cuadro('Tabla 6. Coeficiente turístico por modelo y método de inferencia',data.frame(Modelo=unname(modelo[mod$modelo]),Inferencia=unname(metodos[mod$inferencia]),Coeficiente=f(mod$coeficiente,4),EE=f(mod$error_estandar,4),p=pv(mod$p_valor),`AME (pp)`=f(mod$efecto_marginal_pp),`IC AME 95 %`=paste(f(mod$limite_inferior_pp),f(mod$limite_superior_pp),sep=' a '),check.names=FALSE),'Los coeficientes Logit, Probit y lineal tienen escalas distintas. Los AME se presentan en pp.'),
 fig(6,'Efectos marginales promedio por especificación'),
 '## Robustez e influencia provincial','',
 cuadro('Tabla 7. Sensibilidad de la estimación turística',data.frame(Escenario=rob$escenario,N=num(rob$observaciones),Coeficiente=f(rob$coeficiente,4),p=pv(rob$p_valor),`AME (pp)`=f(rob$efecto_marginal_pp),`IC AME 95 %`=paste(f(rob$marginal_inferior_pp),f(rob$marginal_superior_pp),sep=' a '),check.names=FALSE),'Inferencia HC1 provincial. Cada indicador alternativo tiene su propia escala; los AME de submuestras se promedian sobre sus propios ocupados.'),
 fig(7,'Robustez del modelo Logit ajustado'),fig(8,'Influencia de cada provincia'),fig(10,'Sensibilidad a Pichincha y Galápagos'),
 cuadro('Tabla 8. Inferencia del coeficiente principal',data.frame(Método=unname(metodos[inf$inferencia]),Coeficiente=f(inf$coeficiente,4),EE=f(inf$error_estandar,4),gl=inf$gl,p=pv(inf$p_valor),`IC 95 %`=paste(f(inf$limite_inferior,4),f(inf$limite_superior,4),sep=' a '),check.names=FALSE)),
 fig(9,'Comparación de métodos de inferencia'),
 sprintf('El jackknife arroja p = %s. Al excluir Pichincha, el AME disminuye a %s pp y el valor p del coeficiente es %s. Los 24 modelos de exclusión conservan el signo positivo, pero el resultado no es significativo bajo todos los métodos ni todas las mediciones.',pv(res$p_jackknife),f(res$ame_sin_pichincha_pp),pv(res$p_sin_pichincha)), '',
 paste0('Estado CR2: ',cr2$estado,'. ',cr2$detalle), '',
 '## Información complementaria','',
 cuadro('Tabla 9. Coeficientes completos del Logit ajustado (HC1)',local({z<-coef[coef$modelo=='M2' & coef$inferencia=='HC1_provincia',];data.frame(Término=z$termino,Coeficiente=f(z$coeficiente,4),EE=f(z$error_estandar,4),p=pv(z$p_valor),`Razón de momios`=f(z$odds_ratio,4),check.names=FALSE)})),
 cuadro('Tabla 10. Exclusiones provinciales',data.frame(Provincia=loo$provincia_excluida,Coeficiente=f(loo$coeficiente,4),p=pv(loo$p_valor),`AME (pp)`=f(loo$efecto_marginal_pp),check.names=FALSE)),
 cuadro('Tabla 11. Diagnósticos de ajuste',data.frame(Modelo=unname(modelo[diag$modelo]),`Brier ponderado`=f(diag$brier_ponderado,4),`Predicciones fuera de [0,1]`=num(diag$predicciones_fuera_01),check.names=FALSE),'Diagnósticos dentro de la muestra; no son evidencia de desempeño predictivo externo.'))
concl <- c('# Conclusiones y recomendaciones','',
 sprintf('La intensidad de oferta turística registrada presenta una asociación positiva con el empleo adecuado en el Logit ajustado (AME: %s pp). No obstante, la significancia no se mantiene con el jackknife provincial, al excluir Pichincha ni al utilizar exclusivamente el alojamiento como medida alternativa. La evidencia no permite establecer una relación causal.',f(res$ame_principal_pp)),'',
 'La oferta turística es territorial y sectorialmente heterogénea. La comparación de resultados requiere reconocer que el empleo adecuado es una aproximación parcial a la calidad laboral y que la muestra se refiere a los ocupados de todas las actividades económicas.','',
 'Se recomienda complementar la promoción turística con políticas de calidad laboral y evaluación diferenciada por territorio. Futuras investigaciones podrían incorporar indicadores de demanda por destino, información longitudinal, estructura productiva provincial y medidas más amplias de condiciones de trabajo.','',
 'Persisten tareas de verificación: fecha de corte del catastro, concordancia documental de las proyecciones, lectura integral de los artículos y revisión de sus afirmaciones. CR2 no fue calculado; esta limitación se reporta sin imputar resultados.','')
refs <- c('# Referencias {-}','','::: {#refs}',':::','')
# 4. Verificar claves y preparar configuracion de libro.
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
 'Pendiente: render, auditoría de fuentes, revisión integral de artículos y reproducibilidad.'),
 'documentacion/integracion_quarto_14.md',useBytes=TRUE)
cat('\nSCRIPT 14 COMPLETADO: CAPITULOS INTEGRADOS\n')
cat('Respaldo:',respaldo,'\nReferencias citadas:',length(cb),'\n')
print(data.frame(archivo=names(archivos),bytes=file.info(names(archivos))$size),row.names=FALSE)
cat('RENDER PENDIENTE: ejecutar quarto render --to html y quarto render --to docx\n')
})
