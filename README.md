# Intensidad turística y su relación con la calidad del empleo en Ecuador

![R](https://img.shields.io/badge/R-4.6.1-blue)
![Quarto](https://img.shields.io/badge/Quarto-HTML%20%7C%20Word-blue)
![Reproducción](https://img.shields.io/badge/Tablas%20reproducidas-13%20de%2013-green)
![Estado](https://img.shields.io/badge/Estado-Revisión%20académica-orange)

## Información general

- Universidad Nacional de Loja.
- Carrera de Economía.
- País de estudio: Ecuador.
- Periodo de análisis: 2025.
- Cobertura territorial: 24 provincias.
- Enfoque: cuantitativo, observacional y transversal.

## Resumen

Esta investigación analiza la asociación entre la intensidad provincial de la oferta turística registrada y la probabilidad individual de empleo adecuado en Ecuador.

Se utilizan microdatos de la ENEMDU anual 2025 y registros del catastro turístico, complementados con proyecciones poblacionales provinciales.

El análisis incorpora ponderaciones muestrales, características sociodemográficas, modelos econométricos de elección binaria y pruebas de sensibilidad.

## Objetivo general

Analizar la asociación entre la intensidad provincial de la oferta turística registrada y la probabilidad individual de empleo adecuado en Ecuador.

## Fuentes de información

| Fuente | Información |
|---|---|
| INEC - ENEMDU 2025 | Características individuales y laborales |
| Ministerio de Turismo | Catastro turístico nacional |
| INEC - Proyecciones | Población provincial |
| INEC - ESI 2025 | Entradas y salidas internacionales; análisis complementario |

## Metodología

- Reconstrucción y validación de microdatos.
- Construcción del indicador provincial de intensidad turística.
- Incorporación del diseño complejo de encuesta.
- Estadísticas descriptivas ponderadas.
- Modelo Logit simple y ajustado.
- Modelo Probit ajustado.
- Modelo lineal de probabilidad.
- Efectos marginales promedio.
- Inferencia Taylor y HC1 provincial por separado.
- Jackknife provincial y exclusión individual de provincias.

## Principales resultados

| Indicador | Resultado |
|---|---:|
| Observaciones | 161.906 |
| Provincias | 24 |
| Empleo adecuado ponderado | 38,50451 % |
| Coeficiente Logit ajustado | 0,2850235 |
| Efecto marginal promedio | 5,310666 pp |
| Valor p HC1 provincial | 0,001886 |
| Valor p jackknife provincial | 0,169834 |
| AME sin Pichincha | 1,548491 pp |

Los resultados muestran una asociación positiva en la especificación principal. Sin embargo, la significancia estadística es sensible al método de inferencia, la exclusión de Pichincha y la medición alternativa mediante alojamiento.

La investigación no identifica efectos causales.

## Estructura del proyecto

```text
Turismo_Empleo_Ecuador/
|-- scripts/
|-- datos/
|   |-- originales/
|   `-- procesados/
|-- capitulos/
|-- documentacion/
|-- resultados/
|   |-- tablas/
|   |-- graficos/
|   `-- auditoria/
|-- renv/
|-- renv.lock
|-- references.bib
|-- _quarto.yml
|-- index.qmd
`-- README.md
```

## Organización de los scripts

| Scripts | Función |
|---|---|
| 01-04 | Auditoría y preparación de fuentes |
| 05 y 05B | Validación ENEMDU, catastro y ESI |
| 06-07 | Reconstrucción e índice turístico |
| 08 | Diseño muestral |
| 09 | Estadísticas descriptivas |
| 10 | Modelos econométricos |
| 11 | Pruebas de robustez |
| 12 | Tablas y gráficos finales |
| 13A-13G | Contraste bibliográfico |
| 14 | Integración del informe Quarto |
| 15 | Auditoría técnica |
| 99A | Inventario de reproducibilidad |
| 99B-99D | Reproducción y reanudación |

## Reproducibilidad computacional

La reproducción se realizó en una copia independiente del proyecto mediante procesos separados de R.

- 101 dependencias concordantes con renv.lock.
- 22 scripts principales con sintaxis comprobada.
- 13 de 13 archivos CSV finales concordantes.
- 21 controles técnicos correctos.
- 7 tareas pendientes y una limitación metodológica registrada.

La reproducción se completó mediante reanudaciones sucesivas y utilizó antecedentes bibliográficos previamente almacenados.

El entorno de referencia utiliza R 4.6.1 y renv 1.3.1.

Para reproducir el análisis en otra computadora se requieren las fuentes originales, los insumos documentales y las dependencias registradas.

Los scripts históricos de reanudación pueden requerir adaptación de rutas locales.

## Generación del informe

Una vez preparados los resultados, ejecutar desde la raíz del proyecto:

```bash
quarto render
```

El informe se genera en formato HTML y Word dentro de la carpeta _book.

## Revisión bibliográfica

El informe incorpora 56 referencias: 50 artículos temáticos, dos referencias metodológicas y cuatro fuentes oficiales.

El contraste de los artículos se realizó mediante resúmenes o secciones seleccionadas. No constituye una revisión sistemática ni acredita una lectura integral.

## Limitaciones y pendientes

- Diseño transversal sin identificación causal.
- Exposición turística definida a escala provincial.
- Sensibilidad a provincias influyentes.
- Verificación documental de las proyecciones poblacionales.
- Confirmación de la fecha de corte del catastro.
- Lectura integral de los antecedentes científicos.
- CR2 no calculado.
- Revisión editorial y visual completa pendiente.

## Disponibilidad de datos

Los microdatos originales y las bases procesadas se conservan localmente.

La reproducción requiere obtener los archivos correspondientes de sus fuentes oficiales.

## Estado del proyecto

Reproducción computacional concordante en el entorno de referencia. Investigación en revisión académica y documental.

