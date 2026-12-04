# ============================================================
# UNIVERSIDAD NACIONAL DE LOJA - CARRERA DE ECONOMIA
# Turismo y calidad del empleo en Ecuador
# SCRIPT 12: TABLAS Y GRAFICOS PARA EL INFORME
# Solo utiliza resultados agregados. No reestima modelos.
# Ejecutar desde la raiz del proyecto.
# ============================================================
library(dplyr)
library(ggplot2)
stopifnot(file.exists('_quarto.yml'))
tab <- 'resultados/tablas'
fig <- 'resultados/graficos'
aud <- 'resultados/auditoria'
tf <- file.path(tab, 'finales')
gf <- file.path(fig, 'finales')
for (p in c(tf, gf, aud, 'documentacion'))
  dir.create(p, recursive=TRUE, showWarnings=FALSE)

# 1. Cargar y verificar resultados anteriores.
leer <- function(nombre, carpeta=tab) {
  p <- file.path(carpeta, nombre)
  stopifnot(file.exists(p), file.info(p)$size > 0)
  read.csv(p, stringsAsFactors=FALSE, check.names=FALSE)
}
nacional <- leer('empleo_nacional_diseno.csv')
desc <- leer('descriptivos_variables.csv')
edu <- leer('empleo_caracteristicas.csv')
prov <- leer('descriptivos_provinciales.csv')
corr <- leer('correlacion_turismo_empleo.csv')
coef10 <- leer('coeficientes_modelos_10.csv')
tur10 <- leer('resultados_turismo_10.csv')
ame10 <- leer('efectos_marginales_10.csv')
diag10 <- leer('diagnosticos_modelos_10.csv', aud)
rob <- leer('robustez_modelos_11.csv')
loo <- leer('influencia_provincial_11.csv')
jk <- leer('jackknife_provincial_11.csv')
cr2 <- leer('lineal_cr2_11.csv')
stopifnot(nrow(nacional)==1, nrow(prov)==24, nrow(corr)==4,
          nrow(tur10)==8, nrow(ame10)==8, nrow(rob)==9,
          nrow(loo)==24, nrow(jk)==1, nrow(cr2)==1,
          !anyDuplicated(loo$provincia_excluida),
          sum(prov$observaciones)==161906,
          all(diag10$n==161906), all(diag10$provincias==24))
principal <- rob |> filter(escenario=='Principal: 24 provincias')
m2 <- tur10 |> filter(modelo=='M2',inferencia=='HC1_provincia')
m2t <- tur10 |> filter(modelo=='M2',inferencia=='Taylor_ENEMDU')
pich <- loo |> filter(provincia_excluida=='pichincha')
gal <- loo |> filter(provincia_excluida=='galapagos')
stopifnot(nrow(principal)==1,nrow(m2)==1,nrow(m2t)==1,
          nrow(pich)==1,nrow(gal)==1,
          abs(principal$coeficiente-m2$coeficiente)<1e-5,
          abs(principal$error_estandar-m2$error_estandar)<1e-5,
          abs(jk$coeficiente-m2$coeficiente)<1e-5,
          abs(nacional$porcentaje-38.50451)<1e-5)

# 2. Tablas finales: conservar precision en CSV.
# En Quarto se redondea solo al presentar; no se modifican los resultados.
modelos <- tur10 |>
  left_join(ame10 |> select(modelo,inferencia,efecto_marginal_pp,
    error_estandar_pp,limite_inferior_pp,limite_superior_pp,
    p_marginal=p_valor),by=c('modelo','inferencia'),relationship='one-to-one')
stopifnot(nrow(modelos)==8,!anyNA(modelos$efecto_marginal_pp))
inferencia <- bind_rows(
  m2t |> select(inferencia,coeficiente,error_estandar,gl,p_valor,
                limite_inferior,limite_superior),
  m2 |> select(inferencia,coeficiente,error_estandar,gl,p_valor,
               limite_inferior,limite_superior),
  jk |> select(inferencia,coeficiente,error_estandar,gl,p_valor,
               limite_inferior,limite_superior))
# No se inventan AME jackknife: la prueba anterior es para el coeficiente.
stopifnot(nrow(inferencia)==3,all(is.finite(inferencia$error_estandar)))
influencia <- loo |> arrange(coeficiente)
rob_completa <- bind_rows(rob,
  pich |> select(all_of(names(rob))))
stopifnot(nrow(rob_completa)==10)
tablas <- list(
  T01_empleo_nacional=nacional,
  T02_descriptivos_individuales=desc,
  T03_empleo_caracteristicas=edu,
  T04_resultados_provinciales=prov,
  T05_correlaciones_provinciales=corr,
  T06_coeficientes_completos=coef10,
  T07_modelos_turismo=modelos,
  T08_robustez=rob_completa,
  T09_influencia_provincial=influencia,
  T10_inferencia_modelo_principal=inferencia,
  T11_estado_CR2=cr2,
  T12_diagnosticos=diag10)
for (nombre in names(tablas)) {
  write.csv(tablas[[nombre]], file.path(tf,paste0(nombre,'.csv')),
            row.names=FALSE,na='')
}
# Libro auxiliar de tablas agregadas (no contiene microdatos).
if (requireNamespace('writexl',quietly=TRUE)) {
  writexl::write_xlsx(tablas,file.path(tf,'tablas_finales.xlsx'))
}

# 3. Copiar figuras previas validadas, sin modificar originales.
figuras <- c('intensidad_turistica_provincial.png',
  'empleo_provincial_ic95.png','asociacion_turismo_empleo.png',
  'empleo_intensidad_ic95.png','empleo_educacion.png',
  'efectos_marginales_10.png','robustez_modelos_11.png',
  'influencia_provincial_11.png')
stopifnot(all(file.exists(file.path(fig,figuras))))
stopifnot(all(file.copy(file.path(fig,figuras),gf,overwrite=TRUE)))

# 4. Grafico de inferencia: mismo coeficiente, distintos errores.
# Se compara Taylor, HC1 y CV3J, no se combinan sus varianzas.
inf_plot <- inferencia |> mutate(metodo=factor(inferencia,
  levels=c(jk$inferencia,'HC1_provincia','Taylor_ENEMDU'),
  labels=c('Jackknife provincial','HC1 provincial','Taylor ENEMDU')))
stopifnot(!anyNA(inf_plot$metodo))
tema <- theme_minimal(base_size=12)+theme(
  plot.title=element_text(face='bold'),panel.grid.minor=element_blank(),
  plot.caption=element_text(hjust=0,size=9))
g1 <- ggplot(inf_plot,aes(x=coeficiente,y=metodo))+
  geom_vline(xintercept=0,linetype='dashed',color='grey50')+
  geom_segment(aes(x=limite_inferior,xend=limite_superior,yend=metodo),
               linewidth=0.9,color='#52758A')+
  geom_point(size=3,color='#034E7B')+
  labs(title='Inferencia del modelo Logit ajustado',
       subtitle='Mismo coeficiente; diferentes intervalos al 95%',
       x='Coeficiente del indice turistico',y=NULL,
       caption='ENEMDU 2025. Los metodos de inferencia se presentan por separado.')+tema
ggsave(file.path(gf,'inferencia_modelo_principal.png'),g1,
       width=9,height=4.5,dpi=300,bg='white')

# 5. Influencia de Pichincha y Galapagos: AME sobre cada submuestra.
seleccion <- bind_rows(principal,gal |> select(all_of(names(principal))),
                       pich |> select(all_of(names(principal)))) |>
  mutate(escenario=factor(escenario,
    levels=c(pich$escenario,gal$escenario,principal$escenario),
    labels=c('Sin Pichincha','Sin Galapagos','24 provincias')))
g2 <- ggplot(seleccion,aes(x=efecto_marginal_pp,y=escenario))+
  geom_vline(xintercept=0,linetype='dashed',color='grey50')+
  geom_segment(aes(x=marginal_inferior_pp,xend=marginal_superior_pp,
                   yend=escenario),linewidth=0.9,color='#52758A')+
  geom_point(size=3,color='#034E7B')+
  labs(title='Sensibilidad a provincias influyentes',
       subtitle='Efectos marginales promedio e IC 95% HC1 provincial',
       x='Puntos porcentuales por unidad del indice',y=NULL,
       caption='Cada submuestra tiene su propio promedio ponderado. Asociacion, no causal.')+tema
ggsave(file.path(gf,'sensibilidad_pichincha_galapagos.png'),g2,
       width=9,height=4.5,dpi=300,bg='white')

# 6. Resumen automatico: no ocultar resultados no significativos.
resumen <- data.frame(
  observaciones=principal$observaciones, provincias=principal$provincias,
  empleo_adecuado_pct=nacional$porcentaje,
  coef_principal=principal$coeficiente,
  ame_principal_pp=principal$efecto_marginal_pp,
  p_HC1=principal$p_valor,p_jackknife=jk$p_valor,
  ame_sin_pichincha_pp=pich$efecto_marginal_pp,
  p_sin_pichincha=pich$p_valor,
  reduccion_ame_sin_pichincha_pct=100*(1-pich$efecto_marginal_pp/principal$efecto_marginal_pp),
  ame_sin_galapagos_pp=gal$efecto_marginal_pp,
  exclusiones_positivas=sum(loo$coeficiente>0),
  exclusiones_significativas_HC1=sum(loo$p_valor<.05),
  mediciones_alternativas_no_significativas=sum(rob$p_valor[rob$indicador!='indice_turistico']>=.05),
  estado_CR2=cr2$estado)
write.csv(resumen,file.path(tf,'resumen_resultados.csv'),row.names=FALSE)
writeLines(c('# Notas para el informe final','',
  'Las tablas proceden de los scripts 07 a 11; no se reestiman modelos.',
  'Unidad individual: ocupados de 15 anios y mas. Empleo adecuado aproxima calidad laboral.',
  'Indicador provincial: log de registros distintos ratificados por 10000 habitantes, estandarizado.',
  'Se distinguen errores Taylor ENEMDU, HC1 provincial y jackknife provincial.',
  'La prueba jackknife es del coeficiente; no se dispone de AME jackknife.',
  sprintf('Logit principal: coeficiente %.6f; AME %.4f pp; p HC1 %.6f; p jackknife %.6f.',
          principal$coeficiente,principal$efecto_marginal_pp,principal$p_valor,jk$p_valor),
  sprintf('Sin Pichincha: AME %.4f pp; p del coeficiente %.6f.',pich$efecto_marginal_pp,pich$p_valor),
  sprintf('Sin Galapagos: AME %.4f pp; p del coeficiente %.6f.',gal$efecto_marginal_pp,gal$p_valor),
  sprintf('Exclusiones positivas: %d/24. Significativas HC1 al 5%%: %d/24.',
          sum(loo$coeficiente>0),sum(loo$p_valor<.05)),
  'Las mediciones por alojamiento y otras sensibilidades se reportan aunque no sean significativas.',
  paste('CR2:',cr2$estado,cr2$detalle),
  'La inferencia provincial es aproximada y no integra a la vez el diseno complejo.',
  'No se afirma causalidad ni robustez universal. La oferta registrada no es crecimiento turistico.',
  'Quedan pendientes verificacion documental de fuentes, bibliografia y renderizado final.'),
  'documentacion/notas_resultados_finales.md')

# 7. Inventario de salidas y versiones.
salidas <- c(file.path(tf,paste0(names(tablas),'.csv')),
             file.path(tf,'resumen_resultados.csv'),
             file.path(gf,c(figuras,'inferencia_modelo_principal.png',
                            'sensibilidad_pichincha_galapagos.png')),
             'documentacion/notas_resultados_finales.md')
if (requireNamespace('writexl',quietly=TRUE))
  salidas <- c(salidas,file.path(tf,'tablas_finales.xlsx'))
inv <- data.frame(archivo=salidas,existe=file.exists(salidas),bytes=file.info(salidas)$size)
stopifnot(all(inv$existe),all(inv$bytes>0))
write.csv(inv,file.path(aud,'salidas_script_12.csv'),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(aud,'sessionInfo_12.txt'))
print(resumen,row.names=FALSE)
cat('\nSCRIPT 12 COMPLETADO CORRECTAMENTE\n')
cat('Tablas finales:',length(tablas),'mas resumen\n')
cat('Graficos finales:',length(figuras)+2,'\n')
cat('CR2:',cr2$estado,'\n')
cat('RESULTADOS AGREGADOS LISTOS PARA QUARTO\n')
