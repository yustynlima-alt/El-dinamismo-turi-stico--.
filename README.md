# Intensidad turística y su relación con la calidad del empleo en Ecuador

![R](https://img.shields.io/badge/R-4.6.1-blue)
![Quarto](https://img.shields.io/badge/Quarto-HTML%20%7C%20Word-blue)
![Reproducibilidad](https://img.shields.io/badge/Reproducción%20local-13%2F13-success)
![Auditoría](https://img.shields.io/badge/Controles-15%2F15-success)
![Dependencias](https://img.shields.io/badge/Dependencias-103%2F103-success)

## Información académica

- Universidad Nacional de Loja.
- Carrera de Economía.
- Autores: Andy Lima e Isaac Guevara.
- Periodo de análisis: 2025.
- Última auditoría computacional: 3 de diciembre de 2026.

## Descripción

La investigación analiza la asociación entre la intensidad
provincial de la oferta turística registrada y la probabilidad
individual de empleo adecuado en Ecuador.

Se utiliza un enfoque cuantitativo, observacional y transversal,
con ponderaciones muestrales, controles sociodemográficos
y pruebas de robustez econométrica.

Los resultados representan asociaciones estadísticas
y no relaciones causales.

## Fuentes de información

- ENEMDU anual 2025 — INEC.
- Catastro turístico 2025 — Ministerio de Turismo.
- Entradas y salidas internacionales — INEC.
- Estimaciones y proyecciones poblacionales — INEC.

La información migratoria se utiliza como insumo de auditoría
complementaria y no forma parte del indicador turístico principal.

## Principales resultados

| Indicador | Resultado |
|---|---:|
| Registros de personas ocupadas | 161.906 |
| Provincias analizadas | 24 |
| Empleo adecuado ponderado | 38,50 % |
| Coeficiente Logit ajustado | 0,2850 |
| Efecto marginal promedio | 5,31 pp |
| IC 95 % HC1 del efecto marginal | 2,10 a 8,52 pp |
| Valor p HC1 del coeficiente | 0,0019 |
| Valor p jackknife del coeficiente | 0,1698 |
| AME sin Pichincha | 1,55 pp |
| AME utilizando alojamiento | 0,97 pp |

La asociación principal es positiva, pero su significancia
es sensible a la medición del turismo, la influencia de
Pichincha y el método de inferencia.

## Metodología econométrica

- Diseño muestral complejo de la ENEMDU.
- Modelo Logit simple.
- Modelo Logit ajustado.
- Modelo Probit ajustado.
- Modelo lineal de probabilidad.
- Efectos marginales promedio.
- Inferencia Taylor.
- Errores estándar agrupados por provincia.
- Inferencia jackknife provincial.
- Análisis de sensibilidad.
- Exclusión individual de las 24 provincias.

## Reproducibilidad computacional

| Control | Resultado |
|---|---|
| Versión de R | 4.6.1 |
| Versión de renv | 1.3.1 |
| Dependencias verificadas | 103 de 103 |
| Scripts econométricos ejecutados | 12 de 12 |
| Archivos CSV concordantes | 13 de 13 |
| Archivos del manuscrito concordantes | 10 de 10 |
| Tolerancia de comparación | 1e-8 |
| Render independiente | Correcto |
| Auditoría computacional | 15 de 15 controles |

La reproducción se realizó en una copia independiente,
con una biblioteca propia restaurada desde renv.lock,
utilizando la caché de renv.

No se reutilizaron las bases procesadas ni las tablas finales
del proyecto principal.

La prueba se realizó en la misma computadora.
No constituye una validación en otra máquina sin caché.

## Estructura del proyecto

```text
Turismo_Empleo_Ecuador/
├── datos/
│   ├── originales/
│   └── procesados/
├── scripts/
├── capitulos/
├── documentacion/
├── resultados/
│   ├── auditoria/
│   ├── tablas/
│   └── graficos/
├── renv/
├── _book/
├── _quarto.yml
├── index.qmd
├── references.bib
├── renv.lock
└── README.md
```

## Secuencia econométrica reproducida

Los siguientes scripts fueron ejecutados en procesos
independientes de R y en este orden:

1. 01_auditoria_datos.R
2. 02_preparacion_base.R
3. 05_validacion_microdatos.R
4. 03_validacion_fuentes.R
5. 05b_validacion_esi.R
6. 06_reconstruccion_base.R
7. 07_indice_turistico.R
8. 08_diseno_muestral.R
9. 09_estadisticas_descriptivas.R
10. 10_modelos_econometricos.R
11. 11_pruebas_robustez.R
12. 12_tablas_graficos_finales.R

La integración final utiliza 14_integracion_quarto.R
y los insumos documentales bibliográficos existentes.

Para reproducir el proyecto se requiere R, Quarto,
las fuentes de datos correspondientes y las dependencias
registradas en renv.lock.

Se recomienda trabajar en una copia independiente.

Una vez restauradas las dependencias y ejecutados los scripts
en el orden indicado, generar el manuscrito con:

```bash
quarto render
```

## Producción académica

- 8 páginas HTML.
- 1 documento Word.
- 11 tablas.
- 10 gráficos.
- 56 referencias bibliográficas.
- 50 artículos científicos temáticos contrastados parcialmente.
- 8 artículos con secciones sustantivas consultadas.
- 42 artículos con resúmenes o extractos parciales.
- 0 lecturas integrales certificadas.

## Documentación y evidencias

- [Auditoría definitiva](documentacion/auditoria_definitiva_30b.md)
- [Correcciones editoriales](documentacion/correccion_editorial_27D.md)
- [Correcciones bibliográficas](documentacion/correccion_bibliografica_28E.md)
- [Matriz bibliográfica actualizada](documentacion/contraste_bibliografico_28d.csv)
- [Comparación de resultados](resultados/auditoria/comparacion_29e.csv)
- [Dependencias verificadas](resultados/auditoria/dependencias_29d.csv)
- [Auditoría computacional](resultados/auditoria/controles_30a.csv)
- [Limitaciones](resultados/auditoria/limitaciones_30b.csv)
- [Informe HTML](_book/index.html)

## Limitaciones pendientes

- Lectura integral de los 50 artículos científicos.
- Inferencia CR2 no calculada.
- Verificación de la fecha efectiva del catastro turístico.
- Concordancia documental de las proyecciones poblacionales.
- Reproducción en otra computadora sin caché.
- Verificación de permisos de redistribución de microdatos.

La dependencia summarytools pertenece al código histórico
y no interviene en la secuencia econométrica reproducida.

## Acceso y uso de datos

Los permisos de redistribución de los archivos de datos
incorporados al repositorio y su historial permanecen
pendientes de verificación.

No se debe interpretar su presencia en el repositorio como
una autorización de redistribución. Deben respetarse las
condiciones de las instituciones proveedoras.

## Estado de la investigación

Reproducibilidad computacional local demostrada.

Las limitaciones científicas, metodológicas y documentales
se mantienen explícitas y requieren seguimiento.
