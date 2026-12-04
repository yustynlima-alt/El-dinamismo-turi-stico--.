# Auditoria metodologica del Issue #1

Fecha: 2026-12-03

## Alcance

Validacion de fuentes, reconstruccion, indicador
turistico, diseno muestral y estrategia econometrica.

La auditoria consolida evidencias previamente
generadas. No constituye una nueva reproduccion
integral desde los archivos originales.

## Fuentes

- ENEMDU anual 2025.
- Catastro turistico publicado en febrero de 2025.
- Proyecciones oficiales INEC 2024 y 2025.
- Entradas y salidas internacionales 2025.

La fecha efectiva de extraccion del catastro
permanece pendiente.

## Base analitica

- 334786 registros ENEMDU.
- 161906 registros ocupados.
- 70722 registros de empleo adecuado.
- 91184 registros de otras ocupaciones.
- Cero errores de codificacion detectados.

La variable dependiente distingue empleo adecuado
de las restantes categorias de ocupacion.

## Indicador turistico

IT = registros ratificados distintos / poblacion 2024
multiplicado por 10000.

Posteriormente se aplica logaritmo natural
y estandarizacion entre las 24 provincias.

- Registros ratificados distintos: 29318.
- Poblacion 2024: 17966573.
- Concordancia poblacional: 48 de 48.

El indicador mide intensidad de oferta registrada,
no demanda turistica efectiva.

Las entradas migratorias no identifican
necesariamente destinos turisticos efectivos.

## Diseno muestral

- 150 estratos.
- 7780 UPM anidadas.
- 7630 grados de libertad del diseno.

Empleo adecuado ponderado: 38.504515 %.

El dominio de ocupados se selecciona despues
de construir el diseno sobre la base completa.

## Estrategia econometrica

Logit ponderado con controles de edad, edad
cuadratica, sexo, area y nivel educativo.

El indicador turistico varia entre provincias.

Coeficiente turistico: 0.28502346903075
Efecto marginal promedio: 5.31066585202428 pp.

Error estandar CR2 linealizado: 0.122475291859619
Grados de libertad Satterthwaite: 3.12484408264642
Valor p CR2: 0.098911045271508

IC95 CR2: -0.0960844533143479 a 0.666131391375848

CR2 utiliza una varianza de trabajo identidad
en la escala transformada del logit.

No equivale exactamente al CR2 directo del GLM
ni sustituye la inferencia del diseno muestral.

## Interpretacion

La asociacion estimada es positiva, pero su
significancia al 5% depende de la inferencia.

Taylor y HC1 permiten rechazar la hipotesis nula;
CR2 linealizado y CV3J no permiten rechazarla.

Los resultados son sensibles a Pichincha
y a la definicion restringida de alojamiento.

No se establecen relaciones causales.

## Actividades

1. Identificar fuentes oficiales, periodos y unidades: Avanzada con limitacion.
   Evidencia: Pasos 32, 33 y 34
   Observacion: Fecha efectiva del catastro pendiente

2. Documentar reconstruccion de la base analitica: Validada computacionalmente.
   Evidencia: 35A y 35B: 50 controles
   Observacion: Base provisional sin identificadores individuales

3. Definir y justificar el indicador turistico: Validada computacionalmente.
   Evidencia: 36B y 36C: indicador principal y alternativas
   Observacion: Mide oferta registrada, no demanda efectiva

4. Verificar cobertura y comparabilidad provincial: Validada computacionalmente.
   Evidencia: 24 provincias y 48 cifras poblacionales
   Observacion: Comparabilidad territorial no implica causalidad

5. Validar la variable calidad del empleo: Validada computacionalmente.
   Evidencia: 161906 ocupados; cero errores de codificacion
   Observacion: El denominador corresponde a ocupados, no a PEA

6. Evaluar el diseno muestral y las ponderaciones: Validada computacionalmente.
   Evidencia: 37B y 37C: 18 controles consolidados
   Observacion: Taylor y agrupacion provincial son distintos

7. Diferenciar variacion individual y provincial: Validada computacionalmente.
   Evidencia: Un valor turistico dentro de cada provincia
   Observacion: El regresor turistico varia entre 24 provincias

8. Definir la especificacion econometrica principal: Consolidada retrospectivamente.
   Evidencia: 38B-2 y 38C: inferencia CR2 linealizada
   Observacion: No constituye prerregistro

9. Mantener interpretaciones asociativas: Documentada; integrar al manuscrito.
   Evidencia: Estrategia econometrica 38C
   Observacion: Actualizar resultados, discusion y conclusiones

## Limitaciones actualizadas

- Concordancia poblacional oficial: Resuelta.
- CR2 linealizado del coeficiente turistico: Resuelta bajo varianza de trabajo.
- CR2 directo mediante GLM convencional: No reproducido exactamente.
- CR2 del efecto marginal promedio: No calculado.
- Fecha efectiva de extraccion del catastro: Pendiente.
- Lectura integral de los articulos: Pendiente.
- Permisos de redistribucion de microdatos: Pendiente.
- Reproduccion en otro equipo fisico: Pendiente.
- Identificacion causal: Limitacion del estudio.
- Sensibilidad a Pichincha: Limitacion del estudio.
- Prerregistro de la especificacion: No realizado.
- Actualizacion integral del manuscrito: Pendiente.
- Advertencia historica de sincronizacion renv: Pendiente de comprobacion.
- Conservacion de scripts de auditoria 32 a 36: Pendiente de inventario.

## Resultado de auditoria

Grupos de evidencia correctos: 15 de 15

Archivos protegidos intactos: TRUE

La auditoria computacional fue satisfactoria.

El cierre formal del Issue #1 requiere incorporar
las evidencias al manuscrito y evaluar los
pendientes metodologicos y documentales.

No se modificaron las bases ni las estimaciones.
