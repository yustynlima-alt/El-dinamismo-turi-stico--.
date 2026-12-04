# Estrategia econometrica definitiva

Fecha: 2026-12-03

## Especificacion principal

Modelo logit ponderado para la probabilidad
de empleo adecuado entre personas ocupadas.

Variable dependiente: calidad_empleo.
Variable explicativa principal: indice_turistico.
Controles: edad, edad al cuadrado, sexo,
area de residencia y nivel educativo.

La especificacion se consolido durante la revision
metodologica. No constituye un prerregistro.

## Unidad de analisis

161906 registros individuales ocupados.
24 provincias.

El resultado laboral varia individualmente.
El indicador turistico varia provincialmente.

## Inferencia

- Linealizacion de Taylor para el diseno muestral.
- HC1 agrupado por provincia.
- CR2 sobre el modelo linealizado de trabajo.
- Jackknife mediante exclusion provincial.

CR2 utiliza una varianza de trabajo identidad
en la escala transformada del logit ponderado.

La implementacion reducida fue validada mediante
matrices completas y clubSandwich 0.7.0 aplicado
al modelo lineal de trabajo equivalente.

No es una reproduccion exacta del CR2 directo
sobre GLM, ni sustituye el diseno muestral complejo.

## Resultados CR2

Coeficiente: 0.28502346903075
Error estandar: 0.122475291859619
Grados de libertad: 3.12484408264642
Valor p: 0.098911045271508
IC inferior: -0.0960844533143479
IC superior: 0.666131391375848
Odds ratio: 1.32979323671362

## Interpretacion

El coeficiente turistico estimado es positivo.
La significancia al 5% no es robusta frente a
todos los metodos de inferencia considerados.

CR2 y jackknife incluyen cero en el intervalo
de confianza del coeficiente turistico al 95%.

No se debe interpretar la ausencia de significancia
como evidencia de ausencia de asociacion.

## Efectos marginales

El efecto marginal promedio historico del modelo
principal es de aproximadamente 5.31 pp.

El resultado CR2 calculado corresponde al coeficiente
logit, no al efecto marginal promedio.

No se atribuye al efecto marginal el valor p de CR2
obtenido para el coeficiente.

## Sensibilidad territorial

Provincia de mayor apalancamiento: pichincha
Apalancamiento maximo: 0.703393251594742

Los resultados previos muestran sensibilidad
a la exclusion de Pichincha y a la restriccion
del indicador a establecimientos de alojamiento.

## Alcance

Investigacion observacional de corte transversal.
Resultados asociativos, no causales.

No se descarta endogeneidad ni confusores omitidos.
La variable turistica mide oferta registrada,
no demanda efectiva, ingresos ni gasto turistico.

No se seleccionan modelos buscando significancia.

## Reproducibilidad

Script definitivo: 38b2_inferencia_cr2_issue1.R.
Script de consolidacion: 38c_consolidacion_issue1.R.

Se conserva el historial de los intentos anteriores.
El script 38b2 fue ejecutado satisfactoriamente,
aunque dump emitio una advertencia de deparse.

Validaciones internas: 2 de 2.
Validaciones externas: 5 de 5.
Controles de calculo CR2: 10 de 10.
Controles de consolidacion: 15 de 15.

Las bases, tablas finales y renv.lock permanecen intactos.
