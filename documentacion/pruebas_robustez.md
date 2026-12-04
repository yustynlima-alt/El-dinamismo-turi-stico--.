# Robustez e influencia provincial

Modelo principal: Logit ajustado, misma especificacion del script 10.
Se prueban seis mediciones alternativas, empleo clasificado y 24 exclusiones provinciales.
La escala de los indices no se recalcula al excluir provincias.
Los perfiles identicos se compactan conservando pesos, casos y N individual.
La equivalencia del coeficiente y EE HC1 principal se contrasta con el script 10.
Los intervalos HC1 usan t con G-1 grados de libertad; son aproximados.
Los AME son derivadas locales ponderadas; IC delta condicionales a las covariables.
Los AME de submuestras se promedian sobre sus propios ocupados; cambia la poblacion objetivo.
Jackknife CV3J provincial para el coeficiente del Logit principal, centrado en la media de exclusiones.
Referencia: MacKinnon, Nielsen y Webb (2025), https://doi.org/10.1080/07474938.2025.2515161.
CR2-Satterthwaite en modelo lineal compactado: Pendiente CR2 omitido para proteger memoria; CV3J permanece disponible.
Los ajustes territoriales no integran simultaneamente el diseno complejo ENEMDU.
No se excluyen provincias del modelo principal ni se selecciona una medida por significancia.
Los resultados siguen siendo asociaciones, sin identificacion causal.
