#Creacion de base de datos 
# Instalar los paquetes (solo se hace una vez)
install.packages(c("haven", "readxl", "dplyr", "stringr", "tidyr"))

# ======================
# 1. Cargar paquetes
# ======================
library(haven)      # para .sav
library(readxl)     # para Excel
library(dplyr)
library(stringr)
library(tidyr)
# ======================
# 2. Cargar ENEMDU 2025
# ======================
library(haven)
BDDenemdu_personas_2025_anual <- read_sav("Base/1_BDD_ENEMDU_2025_SPSS/BDDenemdu_personas_2025_anual.sav")
View(BDDenemdu_personas_2025_anual)
library(summarytools)

# Resumen completo estilo describe
dfSummary(BDDenemdu_personas_2025_anual, 
          plain.ascii = FALSE, 
          style = "grid", 
          graph.magnif = 0.7)



# Crear la base de trabajo
base <- BDDenemdu_personas_2025_anual %>%
  filter(p03 >= 15,                     # Solo población en edad de trabajar
         !is.na(condact),
         empleo == 1) %>%               # Solo ocupados (recomendado)
  mutate(
    # Variable dependiente
    calidad_empleo = ifelse(condact == 1, 1, 0),
    
    # Controles
    mujer     = ifelse(p02 == 2, 1, 0),
    edad      = as.numeric(p03),
    urbano    = ifelse(area == 1, 1, 0),
    
    # Educación (puedes dejarla categórica o crear dummies)
    educacion = as.numeric(nnivins),
    
    # Provincia
    provincia = as.numeric(prov)
  ) %>%
  select(calidad_empleo, provincia, mujer, edad, urbano, educacion, fexp)

library(readxl)
X1era_quincena_febrero_catastro_nacional_2025_banecuador <- read_excel("Base/1era-quincena-febrero-catastro-nacional-2025-banecuador.xlsx")
View(X1era_quincena_febrero_catastro_nacional_2025_banecuador)

# Resumen completo estilo describe
dfSummary(X1era_quincena_febrero_catastro_nacional_2025_banecuador,
          plain.ascii = FALSE,
          style = "grid",
          graph.magnif = 0.7)
library(readr)
ESI2025 <- read_csv("Base/esi_2025/ESI2025.csv")
View(ESI2025) 
library(summarytools)

# Resumen completo estilo describe de Stata
dfSummary(ESI2025,
          plain.ascii = FALSE,
          style = "grid",
          graph.magnif = 0.7)



#Modelo completo 
library(dplyr)
library(stringr)
library(haven)
library(readr)

# ============================================
# 1. Preparar ENEMDU
# ============================================
base_enemdu <- BDDenemdu_personas_2025_anual %>%
  filter(p03 >= 15,
         !is.na(condact),
         empleo == 1) %>%
  mutate(
    calidad_empleo = ifelse(condact == 1, 1, 0),
    mujer          = ifelse(p02 == 2, 1, 0),
    edad           = as.numeric(p03),
    urbano         = ifelse(area == 1, 1, 0),
    educacion      = as.numeric(nnivins),
    provincia      = as.character(as_factor(prov))
  ) %>%
  select(calidad_empleo, provincia, mujer, edad, urbano, educacion, fexp)

# ============================================
# 2. Catastro → Oferta turística
# ============================================
dinamismo_oferta <- X1era_quincena_febrero_catastro_nacional_2025_banecuador %>%
  mutate(Provincia = str_to_title(str_trim(Provincia))) %>%
  group_by(Provincia) %>%
  summarise(
    establecimientos = n(),
    alojamiento      = sum(`Actividad / Modalidad` == "ALOJAMIENTO", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(provincia = Provincia)

# ============================================
# 3. ESI → Demanda turística (entradas de turistas extranjeros)
# ============================================
dinamismo_demanda <- ESI2025 %>%
  filter(
    tip_movi == "Entrada",
    tip_naci == "Extranjero",
    mot_viam == "Turismo"
  ) %>%
  group_by(pro_jefm) %>%
  summarise(
    entradas_turismo = n(),
    .groups = "drop"
  ) %>%
  rename(provincia = pro_jefm) %>%
  mutate(provincia = str_to_title(str_trim(provincia)))

# Ver el resultado
print(dinamismo_demanda)

# ============================================
# 4. Unir las tres bases
# ============================================
base_final <- base_enemdu %>%
  left_join(dinamismo_oferta, by = "provincia") %>%
  left_join(dinamismo_demanda, by = "provincia")

# Verificar el merge
summary(base_final$establecimientos)
summary(base_final$entradas_turismo)
table(is.na(base_final$establecimientos))
table(is.na(base_final$entradas_turismo))

# ============================================
# 5. Modelos Logit
# ============================================

# Modelo solo con oferta (Catastro)
modelo_oferta <- glm(
  calidad_empleo ~ establecimientos + educacion + edad + mujer + urbano,
  data = base_final,
  family = binomial(link = "logit"),
  weights = fexp
)

# Modelo solo con demanda (ESI)
modelo_demanda <- glm(
  calidad_empleo ~ entradas_turismo + educacion + edad + mujer + urbano,
  data = base_final,
  family = binomial(link = "logit"),
  weights = fexp
)

# Modelo completo (recomendado)
modelo_completo <- glm(
  calidad_empleo ~ establecimientos + entradas_turismo + educacion + edad + mujer + urbano,
  data = base_final,
  family = binomial(link = "logit"),
  weights = fexp
)

summary(modelo_completo)

#Homologar provincias 
cat("=== Provincias en ENEMDU ===\n")
sort(unique(base_enemdu$provincia))

cat("\n=== Provincias en Catastro ===\n")
sort(unique(dinamismo_oferta$provincia))

cat("\n=== Provincias en ESI ===\n")
sort(unique(dinamismo_demanda$provincia))


# ============================================
# Homologar nombres de provincia
# ============================================

# Función para limpiar y estandarizar nombres
limpiar_provincia <- function(x) {
  x %>%
    str_to_title() %>%
    str_trim() %>%
    str_replace_all("Galapagos", "Galápagos") %>%
    str_replace_all("Sucumbios", "Sucumbíos") %>%
    str_replace_all("Santo Domingo De Los Tsáchilas", "Santo Domingo de los Tsáchilas") %>%
    str_replace_all("Santo Domingo de los Tsáchilas", "Santo Domingo de los Tsáchilas")
}

# Aplicar a las tres bases
base_enemdu <- base_enemdu %>%
  mutate(provincia = limpiar_provincia(provincia))

dinamismo_oferta <- dinamismo_oferta %>%
  mutate(provincia = limpiar_provincia(provincia))

dinamismo_demanda <- dinamismo_demanda %>%
  mutate(provincia = limpiar_provincia(provincia))

# Volver a unir
base_final <- base_enemdu %>%
  left_join(dinamismo_oferta, by = "provincia") %>%
  left_join(dinamismo_demanda, by = "provincia")

# Verificar cuántos NAs quedaron
table(is.na(base_final$establecimientos))
table(is.na(base_final$entradas_turismo))

# Ver resumen
summary(base_final$establecimientos)
summary(base_final$entradas_turismo)

#Aplicacion otra ves del modelo
modelo_completo <- glm(
  calidad_empleo ~ establecimientos + entradas_turismo + educacion + edad + mujer + urbano,
  data = base_final,
  family = binomial(link = "logit"),
  weights = fexp
)

summary(modelo_completo)
install.packages("writexl")
library(writexl)

# ============================================
# Exportar la base final
# ============================================

# 1. Guardar en formato CSV (el más universal)
write.csv(base_final, "base_final_turismo_empleo.csv", row.names = FALSE)

# 2. Guardar en formato Excel (más cómodo para revisar)
library(writexl)
write_xlsx(base_final, "base_final_turismo_empleo.xlsx")

# 3. Guardar en formato RDS (recomendado si vas a seguir trabajando en R)
saveRDS(base_final, "base_final_turismo_empleo.rds")
