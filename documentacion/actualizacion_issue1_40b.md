# Actualización del manuscrito — paso 40B

## Alcance

Preparada a partir del archivo `revision_manuscrito_40A.txt` y de la evidencia agregada 34B–39. Se conserva el script 12 como generador histórico; el script 40 integra después la evidencia CR2 ya calculada y validada. No reestima modelos ni modifica datos originales, bases procesadas o renv.lock. Se conservan los borradores bibliográficos y las 56 referencias.

## Secuencia

1. Mantener los resultados históricos del script 12 y las auditorías 38B-2, 38C y 39 de la misma base. Si se recalculan, ejecutar 12 antes de 38B-2, 38C y 39.
2. Ejecutar `scripts/40_integrar_resultados_issue1.R` para actualizar T10, T11, resumen, figura de inferencia, libro agregado (si disponible) y notas. Los demás CSV y PNG se conservan.
3. Ejecutar `scripts/14_integracion_quarto.R` para regenerar los capítulos y la bibliografía con las correcciones anteriores y las nuevas evidencias. Si se vuelve a ejecutar el script 12, repetir el 40 antes del 14.
4. Ejecutar `quarto render` en terminal, después de cerrar Word y cualquier archivo bloqueado.
5. Ejecutar `scripts/15_auditoria_final.R` y revisar visualmente ambos formatos antes de publicar.

## Controles y limitaciones

- Se comprobaron fuera de R los valores p y los intervalos t de los cuatro métodos a partir del CSV 39. No se ejecutaron R ni Quarto en la preparación del paquete. La instalación verifica huellas y sintaxis R localmente.
- CR2 se refiere al coeficiente del Logit ponderado en la escala linealizada con varianza de trabajo identidad, no al AME ni al CR2 directo del GLM. La asociación no es significativa al 5 % con CR2 linealizado o jackknife.
- Las 48 cifras poblacionales coinciden según 34B. No se certifica fecha efectiva del catastro, lectura integral de los artículos, permisos de redistribución, sincronización completa de renv ni reproducción en otro equipo.
- Las auditorías 32–36 todavía requieren recuperación de sus scripts específicos. La auditoría 39 es una consolidación de evidencia histórica; no acredita una reproducción ampliada desde cero.
- No se debe publicar información sin permisos. El cierre formal del Issue #1 sigue pendiente de evaluación.
