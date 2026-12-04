# Corrección editorial 27D — alcance y trazabilidad

Archivos sustituidos: `index.qmd`, `capitulos/resultados.qmd`, `references.bib` y `scripts/14_integracion_quarto.R`. Las matrices de evidencia 13C–13G se conservan como registros históricos; el saneamiento bibliográfico se aplica en la integración final del script 14, incluso si se regeneran los borradores. No se alteran bases, CSV, PNG ni estimaciones.

- 11 tablas con anchos explícitos y alineación numérica; etiquetas abreviadas o traducidas a nombres legibles. 405 celdas puramente numéricas e intervalos cotejados; mismos valores (solo espacio inseparable en p < 0,0001).
- 10 figuras numeradas según su orden de aparición; se amplía el ancho de presentación de 95 % a 100 %. No se modifica la resolución ni las etiquetas internas de los PNG.
- Resumen y palabras clave añadidos a la presentación. El AME del resumen se obtiene del CSV en el generador.
- 56 claves y DOI conservados. Se eliminan seis campos `number` mal serializados como `list(...)` sin inferir fascículos. Se decodifica `&amp;` y se normalizan mayúsculas de dos apellidos. Los autores de `brasil_genero` se corrigen a Ana Letícia Sousa, Caio César Soares Gonçalves y Diomira Maria Cicci Pinto Faria, según la ficha editorial: https://ojsull.webs.ull.es/ojs/index.php/Revista/article/view/3728 (DOI 10.25145/j.pasos.2024.22.004). No constituye verificación integral de metadatos ni lectura de los artículos.
- Pruebas locales: Pandoc interpretó los anchos de las 11 tablas; HTML de prueba con 56 referencias, 11 tablas y 10 imágenes; vista de prueba del capítulo de resultados en Word revisada. No se ejecutó R ni Quarto en el entorno de revisión. Debe comprobarse el render definitivo en RStudio.
- Índice de Word: actualizar el campo automático después de generar el archivo (clic derecho > Actualizar campo > Actualizar toda la tabla). Portada institucional ampliada y numeración de páginas siguen sujetas a las instrucciones del profesor.
- Pendientes: comprobar las fuentes y bibliografía, el render final y la reproducción limpia. No publicar nuevos cambios hasta confirmar privacidad y permisos de redistribución de las bases ya subidas.
