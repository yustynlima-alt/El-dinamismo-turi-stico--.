# SCRIPT 13B: CONTRASTE DE ANTECEDENTES ORIGINALES
# Ejecutar desde la raiz. No instala paquetes ni modifica QMD o bibliografia original.
stopifnot(file.exists("_quarto.yml"))
dir.create("documentacion", showWarnings=FALSE, recursive=TRUE)
dir.create("resultados/auditoria", showWarnings=FALSE, recursive=TRUE)
ruta <- "documentacion/fuentes_preverificadas_13.csv"
stopifnot(file.exists(ruta))
prev <- read.csv(ruta, stringsAsFactors=FALSE, fileEncoding="UTF-8", na.strings="")
stopifnot(nrow(prev)==6, !anyDuplicated(prev$clave))
nuevas <- data.frame(
  linea_original = c("35", "39", "41", "47", "57", "59", "61", "65", "69", "79", "81", "85", "97", "125", "127"),
  clave = c("lopez2024", "arana2020", "burbano2021", "roque2026", "quintero2025", "flores2024", "serrano2024", "vera2026", "moya2021", "nguyen2025", "ribeiro2024", "aucancela2025", "castro2024", "alcivar2020", "gomez2024"),
  autores = c("López Paredes, Carlos Roberto and Yaulema Brito, Luis and Flores Albán, Emilio and Vega Bonilla, Roberto", "Arana Luna, Luis Alberto", "Burbano, Diana V. and Meredith, Thomas C.", "Roque Barrera, Jeniffer Paulette and Uriguen Aguirre, Patricia Alexandra", "Quintero Montaño, Washington and Linthon Delgado, Diego and Espinosa Calderón, Luis", "Flores Merchán, Luis Arturo", "Serrano Troncoso, Damián Esteban", "Vera Ortega, Reinaldo Saul and Scott Suárez, Geraldine Amarilis and Chevez Villanueva, María Sol and Tenelanda Mora, Darlyn Bryan", "Moya Guerra, Liszeth Vanessa", "Nguyen, Phuc Canh and Schinckus, Christophe and Chong, Felicia Hui Ling and Nguyen, Binh Quang and Tran, Duyen Le Thuy", "Ribeiro, Luiz Carlos de Santana and Santos, Fernanda Rodrigues dos and Moura, Fábio Rodrigues de and Montenegro, Rosa Lívia Gonçalves and Freitas, Elton Eduardo", "Aucancela Chimbolema, Rubén and Tite Cunalata, Gabriel Marcelo and Palacios Miranda, Christian Fabian and Cuesta Chávez, Giovanna Alejandra", "Castro Mejía, Ámbar Xiomara and Garcia Solorzano, Carlos Jimmy and Rivera Velasco, José Luis and Yela Burgos, Roger Tomas and Paucarima Villacis, Erika Michelle", "Alcívar-Zambrano, Darío-Javier and Espinoza-Centeno, Ana-María and Arteaga-García, María-Elizabeth and Escobar-Segovia, Kenny-Fernando", "Gómez García, Antonio Ramón and Silva-Peñaherrera, Michael and Merino-Salazar, Pamela and Benavides, Fernando G."),
  anio = c("2024", "2020", "2021", "2026", "2025", "2024", "2024", "2026", "2021", "2025", "2024", "2025", "2024", "2020", "2024"),
  titulo = c("Análisis de la participación del turismo en los ingresos nacionales ecuatoriano durante el periodo 2012-2023", "La incidencia del turismo en el empleo del cantón La Maná provincia de Cotopaxi en el periodo 2014-2019", "Effects of tourism growth in a UNESCO World Heritage Site: resource-based livelihood diversification in the Galapagos Islands, Ecuador", "Contribución del turismo al crecimiento económico del Ecuador: Evidencia para el período 2016–2025", "Efectos asimétricos de la pandemia por Covid-19 en el mercado laboral ecuatoriano: un análisis de la calidad del empleo urbano en un contexto de heterogeneidad estructural", "Análisis del Empleo Adecuado en Ecuador durante el 2023, a través de la integración de Modelos Econométricos y Algoritmos de Machine Learning", "Las determinantes de la calidad del empleo en el Ecuador en el periodo 2019-2023", "Cambios estructurales en la composición del empleo adecuado en Ecuador: un análisis descriptivo de la ENEMDU", "Análisis de la dinámica del empleo en el Ecuador, periodo 2007 - 2016", "Tourism and contribution to employment: global evidence", "Determinants of tourist employment in Brazilian microregions: A dynamic panel data approach", "Efectos del turismo comunitario en los indicadores socioeconómicos de las provincias del oriente Ecuatoriano", "El Turismo como Motor de Desarrollo Económico Local en Quevedo del 2000 al 2022", "ENEMDU Ecuador: Estudio cuantitativo de la percepción de la Seguridad y Salud, junio del 2018", "Perfil de la seguridad y salud en el trabajo: República del Ecuador"),
  tipo = c("article", "mastersthesis", "article", "article", "article", "mastersthesis", "misc", "article", "mastersthesis", "article", "article", "article", "article", "article", "book"),
  publicacion = c("Aula Virtual", "Universidad ECOTEC", "Journal of Sustainable Tourism", "Ciencia y Educación", "Revista de Economía del Rosario", "Universidad de Las Américas", "Universidad del Azuay", "Polo del Conocimiento", "Universidad Andina Simón Bolívar", "Journal of Economics and Development", "Journal of Regional Science", "Polo del Conocimiento", "Revista Veritas de Difusão Científica", "Salud UIS", "Universidad Espíritu Santo"),
  doi = c("10.5281/zenodo.11121898", "", "10.1080/09669582.2020.1832101", "10.5281/zenodo.21865345", "10.12804/revistas.urosario.edu.co/economia/a.15059", "", "", "", "", "10.1108/JED-07-2024-0269", "10.1111/jors.12723", "10.23857/pc.v10i11.10663", "10.61616/rvdc.v5i2.168", "10.18273/revsal.v52n3-2020004", ""),
  url = c("https://aulavirtual.web.ve/revista/ojs/index.php/aulavirtual/article/view/286", "https://repositorio.ecotec.edu.ec/handle/123456789/1841", "https://doi.org/10.1080/09669582.2020.1832101", "https://www.cienciayeducacion.com/index.php/journal/article/view/zenodo.21865345", "https://revistas.urosario.edu.co/index.php/economia/article/view/15059", "https://dspace.udla.edu.ec/handle/33000/16797", "https://dspace.uazuay.edu.ec/handle/datos/14737", "https://polodelconocimiento.com/ojs/index.php/es/article/view/12080/html", "https://redi.cedia.edu.ec/document/31339", "https://www.emerald.com/jed/article/27/1/22/1239738/Tourism-and-contribution-to-employment-global", "https://doi.org/10.1111/jors.12723", "https://polodelconocimiento.com/ojs/index.php/es/article/view/10663", "https://revistaveritas.org/index.php/veritas/article/view/168", "https://revistas.uis.edu.co/index.php/revistasaluduis/article/view/10144", "https://repositorio.uisek.edu.ec/handle/123456789/5590"),
  metodo = c("Estadística multivariada y comparación de medias, 2012-2023", "Estudio de caso 2014-2019", "Pendiente de contraste metodológico integral", "Modelo econométrico longitudinal, 2016-2025", "Logit ordenado generalizado; ENEMDU 2019, 2021, 2022", "Logit, Probit y aprendizaje automático", "Logit transversal por año", "Descriptivo longitudinal, 2007 a mayo 2026", "Análisis de políticas laborales y Logit", "Panel de 148 economías, 2002-2017", "Panel dinámico de microrregiones", "Panel provincial 2014-2024", "Revisión documental cualitativa", "Estudio cuantitativo ENEMDU junio 2018", "Diagnóstico de seguridad y salud según recomendaciones OIT"),
  aporte = c("Contextualiza ingresos y actividad turística provincial.", "Contexto local de turismo y empleo.", "Diversificación de medios de vida en Galápagos.", "Relaciona indicadores turísticos con PIB real.", "Reporta precarización especialmente en jóvenes y personas con baja escolaridad.", "Antecedente metodológico de empleo adecuado.", "Analiza factores individuales asociados a calidad laboral.", "Documenta cambios en composición educativa y laboral del empleo adecuado.", "Antecedente de probabilidad de empleo.", "Relaciona inversión y consumo turístico con empleo; destaca instituciones.", "Examina especialización, urbanización y diversificación en empleo turístico.", "Reporta asociaciones con PIB, desempleo y pobreza.", "Contexto de diversificación e infraestructura turística local.", "Fundamenta dimensión de seguridad y salud laboral.", "Contextualiza dimensiones no medidas por empleo adecuado."),
  limite = c("No estima empleo adecuado.", "Tesis; no generalizar al país.", "No demuestra la asociación individual estimada aquí.", "Pocas observaciones; corregir año original 2025 a 2026.", "Calidad multidimensional distinta; volumen 2024, cita editorial 2025.", "Tesis; no estima turismo.", "Trabajo de titulación; Serrano es autor y Mejía Matute es directora según ficha completa.", "No estima turismo; DOI pendiente de comprobación.", "Tesis; variable dependiente no necesariamente equivalente.", "Empleo agregado, no empleo adecuado individual.", "Brasil; empleo sectorial, no calidad individual.", "Amazonía y turismo comunitario; revisar construcción de datos y causalidad.", "No estima probabilidad de empleo adecuado.", "Año de datos 2018; publicación 2020.", "Libro/informe; no artículo ni estimación turística. Año 2024 según ISBN; depósito 2025."),
  volumen = c("5", "", "29", "7", "27", "", "", "11", "", "27", "64", "10", "5", "52", ""),
  numero = c("12", "", "8", "8", "1", "", "", "7", "", "1", "5", "11", "2", "3", ""),
  paginas = c("161--178", "", "1270--1289", "123--143", "1--31", "", "", "", "", "22--37", "1622--1646", "", "1680--1709", "", ""),
  stringsAsFactors=FALSE
)
nuevas$linea_original <- as.integer(nuevas$linea_original)
nuevas$anio <- as.integer(nuevas$anio)
nuevas$estado <- "Fuente localizada; lectura integral y validacion de afirmaciones pendientes"
prev2 <- data.frame(linea_original=match(prev$clave,c("reinoso2025","quintana2024","gordillo2023")),
  clave=prev$clave, autores=prev$autores, anio=prev$anio, titulo=prev$titulo,
  tipo=prev$tipo, publicacion=ifelse(prev$tipo=="techreport","Banco Interamericano de Desarrollo",prev$revista),
  doi=prev$doi,url=prev$url_editorial,metodo=prev$metodo,aporte=prev$aporte,limite=prev$limite,
  volumen=prev$volumen,numero=prev$numero,paginas=prev$paginas,
  estado=prev$estado, stringsAsFactors=FALSE)
prev2$linea_original <- c(29L,31L,73L)[prev2$linea_original]
registro <- rbind(prev2,nuevas)
stopifnot(nrow(registro)==21, !anyDuplicated(registro$clave),
          !anyDuplicated(tolower(na.omit(registro$doi[nzchar(registro$doi)]))))
registro$origen <- ifelse(is.na(registro$linea_original),"Complementaria","Marco teorico original")
registro$texto_completo_revisado <- "No"
registro$afirmacion_validada <- "Pendiente"
registro$pagina_o_seccion <- ""
registro$decision <- "Candidata; revisar texto completo"
write.csv(registro,"documentacion/matriz_contraste_13b.csv",row.names=FALSE,fileEncoding="UTF-8",na="")
# Exportar BibTeX candidato separado. No declarar referencias listas para publicacion.
limpiar <- function(x) { if(is.na(x)) "" else as.character(x) }
entradas <- vapply(seq_len(nrow(registro)), function(i) {
  a <- registro[i,]
  campos <- c(author=a$autores,title=paste0("{",a$titulo,"}"),year=a$anio,
              doi=a$doi,url=a$url,volume=a$volumen,number=a$numero,pages=a$paginas)
  campo_pub <- switch(a$tipo,article="journal",mastersthesis="school",techreport="institution",book="publisher","howpublished")
  campos <- c(campos,setNames(a$publicacion,campo_pub))
  campos <- vapply(campos,limpiar,character(1))
  campos <- campos[nzchar(campos)]
  paste0("@",a$tipo,"{",a$clave,",\n  ",paste(paste0(names(campos)," = {",campos,"}"),collapse=",\n  "),"\n}")
},character(1))
writeLines(enc2utf8(entradas),"documentacion/referencias_candidatas_13b.bib",useBytes=TRUE)
resumen <- data.frame(publicaciones=nrow(registro), menciones_originales=sum(!is.na(registro$linea_original)),
  articulos=sum(registro$tipo=="article"), otros=sum(registro$tipo!="article"),
  lectura_integral_confirmada=sum(registro$texto_completo_revisado=="Si"))
write.csv(resumen,"resultados/auditoria/resumen_bibliografico_13b.csv",row.names=FALSE)
print(resumen,row.names=FALSE)
print(table(registro$tipo))
print(registro[c("linea_original","clave","anio","tipo","doi")],row.names=FALSE)
cat("\nSCRIPT 13B: CONTRASTE PRELIMINAR COMPLETADO\n")
cat("NO EQUIVALE A 50 ARTICULOS VERIFICADOS\n")
cat("BIBLIOGRAFIA ORIGINAL Y CAPITULOS SIN MODIFICACIONES\n")
