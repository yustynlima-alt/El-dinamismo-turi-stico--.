# Modelos econometricos

M1: Logit sin controles. M2: Logit ajustado (principal).
M3: Probit ajustado. M4: modelo de probabilidad lineal ajustado.
Controles: edad, edad al cuadrado, sexo, residencia urbana y educacion categorica.
Referencias: hombre, rural y educacion basica.
Se conserva el dominio de 161906 ocupados de las 24 provincias.
El indice mide intensidad de oferta registrada, no crecimiento ni visitas.
Una unidad equivale a una desviacion estandar del logaritmo de intensidad entre provincias.
Se presentan varianzas Taylor del diseno ENEMDU y HC1 agrupadas por provincia por separado.
La segunda usa t con 23 grados de libertad; no integra simultaneamente la estratificacion.
Con solo 24 grupos y posible influencia de Galapagos, la inferencia territorial es aproximada.
Los efectos marginales son derivadas promedio ponderadas con IC delta condicionales.
Los odds ratios son razones de momios, no cambios porcentuales de probabilidad.
No se incluyen efectos fijos provinciales porque absorberian el indicador provincial.
Se omiten entradas migratorias del modelo principal por cobertura y validez territorial.
El modelo lineal es una comprobacion; puede predecir fuera del intervalo 0-1.
No se interpretan los coeficientes como efectos causales.
Las pruebas de robustez del script 11 evaluaran influencia provincial y mediciones alternativas.
