# Obtener y preparar datos ####
# Paquetes necesarios
library(WDI)
library(dplyr)
library(tidyr)
library(stringr)

# 1. Definir indicadores y nombres de variables en R
indicadores <- c(
  mort_men5     = "SH.DYN.MORT",      # Mortalidad <5 años (por 1000 nv)
  vac_dpt       = "SH.IMM.IDPT",      # Cobertura DPT (%)
  esp_vida      = "SP.DYN.LE00.IN",   # Esperanza de vida al nacer (años)
  med_1000      = "SH.MED.PHYS.ZS",   # Médicos por 1000 hab
  por_pib_salud = "SH.XPD.CHEX.GD.ZS",# Gasto salud (% PIB)
  usd_salud_pc  = "SH.XPD.CHEX.PC.CD",# Gasto salud per cápita (USD)
  agu_pot       = "SH.H2O.SMDW.ZS",   # Agua potable segura (%)
  saneamiento   = "SH.STA.BASS.ZS",   # Saneamiento básico (%)
  esc_esp       = "SE.SCH.LIFE",      # Años esperados de escolaridad
  por_int       = "IT.NET.USER.ZS",   # Uso de Internet (% población)
  pib_pc_usd    = "NY.GDP.PCAP.CD"    # PIB per cápita (USD corrientes)
)

# 2. Descargar datos anuales 2010-2024 para todos los países
wdi_datos <- WDI(
  country   = "all",
  indicator = indicadores,
  start     = 2010,
  end       = 2024,
  extra     = TRUE
)

wdi_datos = wdi_datos %>% select(-iso2c, -status, -lastupdated, -capital,
                         -longitude, -latitude, -lending)

wdi_datos <- wdi_datos %>% 
  rename(
    iso = iso3c,
    ingreso = income)


names(wdi_datos)
View(wdi_datos)
write.csv(wdi_datos, "wdi_datos_mundo.csv ")

# P_0 (caso de emergencia)#### 
wdi_datos = read.csv("wdi_datos_mundo.csv ")

# Objetivo 1 ####

# Construir la base quinquenal país–periodo y resumir la completitud de los indicadores

library(dplyr)

# Definir continente (variable ilustrativa) a partir de región e iso 
# Conjunto de países que se consideran Oceanía dentro de East Asia & Pacific
iso_oceania <- c(
  "AUS","NZL","FJI","PNG","SLB","VUT","WSM","TON",
  "KIR","MHL","FSM","PLW","NRU","TUV","PYF","ASM","GUM"
)

wdi_paises <- wdi_datos %>%
  # excluir agregados regionales y países sin clasificación de ingreso útil
  filter(
    region  != "Aggregates",
    ingreso %in% c("Low income", "Lower middle income",
                   "Upper middle income", "High income")
  ) %>%
  # crear continente e ingreso como variables ilustrativas
  mutate(
    continente = case_when(
      iso %in% iso_oceania ~ "Oceanía",
      region %in% c("Latin America & Caribbean", "North America") ~ "América",
      region == "Europe & Central Asia" ~ "Europa",
      region == "Sub-Saharan Africa" ~ "África",
      region %in% c("East Asia & Pacific", "South Asia",
                    "Middle East & North Africa") ~ "Asia",
      TRUE ~ NA_character_
    ),
    continente = factor(
      continente,
      levels = c("América", "Europa", "África", "Asia", "Oceanía")
    ),
    ingreso = factor(
      ingreso,
      levels = c("Low income", "Lower middle income",
                 "Upper middle income", "High income"),
      labels = c("Bajo ingreso", "Ingreso medio-bajo",
                 "Ingreso medio-alto", "Alto ingreso")
    )
  )

# Construir la variable de periodo (bloques de 5 años) 
wdi_quinq <- wdi_paises %>%
  mutate(
    periodo = case_when(
      year >= 2010 & year <= 2014 ~ "2010-2014",
      year >= 2015 & year <= 2019 ~ "2015-2019",
      year >= 2020 & year <= 2024 ~ "2020-2024",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(periodo))

# Definir indicadores cuantitativos a promediar por quinquenio 
vars_indicadores <- c(
  "mort_men5", "vac_dpt", "esp_vida", "med_1000",
  "por_pib_salud", "usd_salud_pc", "agu_pot",
  "saneamiento", "esc_esp", "por_int", "pib_pc_usd"
)

# Calcular promedios quinquenales (regla: ≥ 3 años con dato)
base_quinq <- wdi_quinq %>%
  group_by(iso, country, region, continente, ingreso, periodo) %>%
  summarise(
    across(
      .cols = all_of(vars_indicadores),
      .fns  = ~ if (sum(!is.na(.x)) >= 3) mean(.x, na.rm = TRUE) else NA_real_,
      .names = "{.col}"
    ),
    .groups = "drop"
  )

# Resumen de completitud para los indicadores núcleo
# Indicadores núcleo que se usarán en PCA, clasificación y modelos
vars_core <- c(
  "mort_men5",   # mortalidad <5 años
  "esp_vida",    # esperanza de vida
  "vac_dpt",     # vacunación DPT
  "saneamiento", # saneamiento básico
  "por_pib_salud", "usd_salud_pc", # gasto en salud
  "por_int",     # uso de Internet
  "pib_pc_usd"   # PIB per cápita
)

resumen_periodos <- base_quinq %>%
  mutate(
    tiene_alguno_core = if_any(all_of(vars_core), ~ !is.na(.x)),
    completo_core     = if_all(all_of(vars_core), ~ !is.na(.x))
  ) %>%
  group_by(periodo) %>%
  summarise(
    n_paises_total     = n_distinct(iso),
    n_con_alguno_core  = sum(tiene_alguno_core),
    n_core_completo    = sum(completo_core),
    prop_core_completo = n_core_completo / n_paises_total,
    .groups = "drop"
  )

resumen_periodos




# Objetivo 2 ####
# Describir la situación y evolución de los indicadores por grupo de ingreso y periodo

library(dplyr)
library(ggplot2)

#  Resúmenes por grupo de ingreso y periodo 

# Indicadores de salud infantil y prevención (incluye WASH)
resumen_salud_ingreso <- base_quinq %>%
  group_by(ingreso, periodo) %>%
  summarise(
    n_paises         = n_distinct(iso),
    mort_men5_mean   = mean(mort_men5,   na.rm = TRUE),
    esp_vida_mean    = mean(esp_vida,    na.rm = TRUE),
    vac_dpt_mean     = mean(vac_dpt,     na.rm = TRUE),
    saneamiento_mean = mean(saneamiento, na.rm = TRUE),
    agu_pot_mean     = mean(agu_pot,     na.rm = TRUE),
    .groups = "drop"
  )

# Puedes mirar la tabla en la consola para comparar con la de LaTeX
resumen_salud_ingreso

# Indicadores de desarrollo (educativo, sanitario, económico y tecnológico)
resumen_desarrollo_ingreso <- base_quinq %>%
  group_by(ingreso, periodo) %>%
  summarise(
    n_paises           = n_distinct(iso),
    esc_esp_mean       = mean(esc_esp,       na.rm = TRUE),
    med_1000_mean      = mean(med_1000,      na.rm = TRUE),
    por_pib_salud_mean = mean(por_pib_salud, na.rm = TRUE),
    usd_salud_pc_mean  = mean(usd_salud_pc,  na.rm = TRUE),
    por_int_mean       = mean(por_int,       na.rm = TRUE),
    pib_pc_usd_mean    = mean(pib_pc_usd,    na.rm = TRUE),
    .groups = "drop"
  )

resumen_desarrollo_ingreso

base_quinq_mort <- base_quinq %>%
  filter(
    !is.na(ingreso),
    !is.na(periodo),
    !is.na(mort_men5),
    mort_men5 >= 0
  )


# Graficos

g_mort_ingreso <- ggplot(
  base_quinq_mort,
  aes(x = ingreso, y = mort_men5, fill = ingreso)
) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.4, na.rm = TRUE) +
  facet_wrap(~ periodo) +
  labs(
    x = "Grupo de ingreso (variable ilustrativa)",
    y = "Mortalidad en menores de 5 años\n(muertes por 1 000 nacidos vivos)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

g_mort_ingreso

# Guardar el gráfico
ggsave(
  filename = "fig_mort_men5_ingreso_periodo.png",
  plot     = g_mort_ingreso,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)




# Filtrar solo filas con esperanza de vida válida
base_quinq_vida <- base_quinq %>%
  filter(
    !is.na(ingreso),
    !is.na(periodo),
    !is.na(esp_vida),
    is.finite(esp_vida)
  )

nrow(base_quinq_vida)  # verificación rápida

g_esp_ingreso <- ggplot(
  base_quinq_vida,
  aes(x = ingreso, y = esp_vida, fill = ingreso)
) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.4, na.rm = TRUE) +
  facet_wrap(~ periodo) +
  labs(
    x = "Grupo de ingreso (variable ilustrativa)",
    y = "Esperanza de vida al nacer (años)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

# Mostrar el gráfico
g_esp_ingreso

# Guardar el gráfico
ggsave(
  filename = "fig_espvida_ingreso_periodo.png",
  plot     = g_esp_ingreso,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)



# Objetivo 3 ####
# Relaciones bivariadas y pruebas de hipótesis útiles para el análisis

library(dplyr)
library(ggplot2)

# Base general para bivariado: excluimos agregados y sin ingreso
base_bivariada <- base_quinq %>%
  filter(
    !ingreso %in% c("Aggregates", "Not classified"),
    !is.na(ingreso),
    !is.na(periodo)
  )


# Correlaciones de Pearson


# Saneamiento vs agua potable (componente WASH)
base_wash <- base_bivariada %>%
  filter(!is.na(saneamiento), !is.na(agu_pot))

cor_wash <- cor(
  base_wash$saneamiento,
  base_wash$agu_pot,
  use = "complete.obs",
  method = "pearson"
)

cor_wash_test <- cor.test(
  base_wash$saneamiento,
  base_wash$agu_pot
)

cor_wash
cor_wash_test

# Mortalidad <5 años vs vacunación DPT
base_mort_dpt <- base_bivariada %>%
  filter(!is.na(mort_men5), !is.na(vac_dpt))

cor_mort_dpt <- cor(
  base_mort_dpt$mort_men5,
  base_mort_dpt$vac_dpt,
  use = "complete.obs",
  method = "pearson"
)

cor_mort_dpt_test <- cor.test(
  base_mort_dpt$mort_men5,
  base_mort_dpt$vac_dpt
)

cor_mort_dpt
cor_mort_dpt_test

# Mortalidad <5 años vs saneamiento básico
base_mort_san <- base_bivariada %>%
  filter(!is.na(mort_men5), !is.na(saneamiento))

cor_mort_san <- cor(
  base_mort_san$mort_men5,
  base_mort_san$saneamiento,
  use = "complete.obs",
  method = "pearson"
)

cor_mort_san_test <- cor.test(
  base_mort_san$mort_men5,
  base_mort_san$saneamiento
)

cor_mort_san
cor_mort_san_test


# Diferencias de mortalidad entre grupos

# Base para mortalidad por grupo de ingreso
base_mort <- base_bivariada %>%
  filter(!is.na(mort_men5))

# Medias descriptivas por grupo de ingreso
res_medias_mort <- base_mort %>%
  group_by(ingreso) %>%
  summarise(
    n        = n(),
    media_mort = mean(mort_men5, na.rm = TRUE),
    sd_mort    = sd(mort_men5, na.rm = TRUE)
  )

res_medias_mort

# Ingreso medio-alto vs alto ingreso
# H0: la mortalidad <5 años tiene la misma media en ambos grupos
# H1: las medias difieren

base_mort_ma_alto <- base_mort %>%
  filter(ingreso %in% c("Ingreso medio-alto", "Alto ingreso"))

t_mort_ma_alto <- t.test(
  mort_men5 ~ ingreso,
  data      = base_mort_ma_alto
  # Welch por defecto (varianzas desiguales)
)

t_mort_ma_alto

# Bajo ingreso vs ingreso medio-bajo
# H0: la mortalidad <5 años tiene la misma media en ambos grupos
# H1: las medias difieren

base_mort_bajo_mb <- base_mort %>%
  filter(ingreso %in% c("Bajo ingreso", "Ingreso medio-bajo"))

t_mort_bajo_mb <- t.test(
  mort_men5 ~ ingreso,
  data      = base_mort_bajo_mb
)

t_mort_bajo_mb

# 5. Gráfico: mortalidad <5 vs esperanza de vida --------------

base_mort_vida <- base_bivariada %>%
  filter(!is.na(mort_men5), !is.na(esp_vida))

g_disp_mort_vida <- ggplot(
  base_mort_vida,
  aes(x = mort_men5, y = esp_vida, color = ingreso)
) +
  geom_point(alpha = 0.75, size = 1.8) +
  facet_wrap(~ periodo) +
  labs(
    x = "Mortalidad en menores de 5 años\n(muertes por 1 000 nacidos vivos)",
    y = "Esperanza de vida al nacer (años)",
    color = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

g_disp_mort_vida

ggsave(
  filename = "fig_disp_mort_espvida_ingreso_periodo.png",
  plot     = g_disp_mort_vida,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)


base_disp_wash <- base_wash  # ya filtramos arriba

g_disp_wash <- ggplot(
  base_disp_wash,
  aes(x = saneamiento, y = agu_pot, color = ingreso)
) +
  geom_point(alpha = 0.75, size = 1.8) +
  facet_wrap(~ periodo) +
  labs(
    x = "Población con saneamiento básico (%)",
    y = "Población con acceso a agua potable segura (%)",
    color = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 15, hjust = 1)
  )

g_disp_wash

ggsave(
  filename = "fig_disp_wash_ingreso_periodo.png",
  plot     = g_disp_wash,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)


# Objetivo 4 ####
# Análisis de componentes principales (PCA) y gráficos asociados

library(dplyr)
library(FactoMineR)
library(factoextra)
library(ggplot2)

#  Variables activas para el PCA 
vars_pca <- c(
  "mort_men5",     # Mortalidad <5 años
  "esp_vida",      # Esperanza de vida
  "vac_dpt",       # Vacunación DPT
  "saneamiento",   # Saneamiento básico
  "por_pib_salud", # Gasto salud (% del PIB)
  "usd_salud_pc",  # Gasto salud per cápita (USD)
  "por_int",       # Uso de Internet (% población)
  "pib_pc_usd"     # PIB per cápita (USD)
)

# Base para PCA: filas completas en variables activas 
#    (ingreso, continente y periodo se usan como variables ilustrativas)

base_pca <- base_quinq %>%
  filter(
    complete.cases(across(all_of(vars_pca))),
    !is.na(ingreso),
    !ingreso %in% c("Aggregates", "Not classified")
  ) %>%
  as.data.frame()

# 3. Ajustar el PCA sobre la matriz de correlaciones 

res_pca <- PCA(
  base_pca[, vars_pca],
  scale.unit = TRUE,
  ncp        = length(vars_pca),
  graph      = FALSE
)

# Autovalores y varianza explicada
autoval_pca   <- res_pca$eig[, 1]        # autovalores
prop_acum_pca <- res_pca$eig[, 3] / 100  # varianza acumulada (0–1)

k <- length(autoval_pca)

# GRÁFICO 1: Varianza explicada acumulada (CP1, CP2, ...)

df_var_cum <- data.frame(
  componente = 1:k,
  prop_acum  = prop_acum_pca
)

valor_cp2 <- prop_acum_pca[2]  # proporción acumulada hasta la CP2

g_pca_var_cum <- ggplot(df_var_cum, aes(x = componente, y = prop_acum)) +
  geom_line() +
  geom_point(size = 2) +
  geom_hline(yintercept = valor_cp2, linetype = "dotted") +
  geom_point(
    data = df_var_cum[2, , drop = FALSE],
    aes(x = componente, y = prop_acum),
    size = 2.5
  ) +
  annotate(
    "text",
    x = 2,
    y = valor_cp2,
    label = paste0("CP2: ", round(valor_cp2, 3)),
    hjust = -0.1,
    vjust = -0.5,
    size = 3
  ) +
  scale_x_continuous(
    breaks = 1:k
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    x = "Componente principal",
    y = "Proporción de varianza acumulada",
    title = "Varianza explicada acumulada"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Mostrar en el visor
g_pca_var_cum

# Guardar
ggsave(
  filename = "fig_pca_var_cum.png",
  plot     = g_pca_var_cum,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)

# GRÁFICO 2: Gráfico de sedimentación (scree plot de autovalores)

df_scree <- data.frame(
  componente = 1:k,
  autovalor  = autoval_pca
)

g_pca_scree <- ggplot(df_scree, aes(x = componente, y = autovalor)) +
  geom_line() +
  geom_point(size = 2) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  annotate(
    "text",
    x = max(3, round(0.7 * k)),
    y = 1,
    label = "λ = 1 (criterio de Kaiser)",
    vjust = -0.6,
    size = 3
  ) +
  scale_x_continuous(
    breaks = 1:k
  ) +
  labs(
    x = "Componente principal",
    y = "Autovalor",
    title = "Gráfico de sedimentación (PCA sobre R)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_text(face = "bold")
  )

# Mostrar en el visor
g_pca_scree

# Guardar
ggsave(
  filename = "fig_pca_scree.png",
  plot     = g_pca_scree,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)

# GRÁFICO 3: Círculo de correlaciones (CP1 vs CP2)


g_pca_var <- fviz_pca_var(
  res_pca,
  col.var = "black",
  repel   = TRUE
) +
  labs(
    title = "Círculo de correlaciones (CP1 vs CP2)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_text(face = "bold"),
    text       = element_text(size = 11)
  )

# Mostrar
g_pca_var

# Guardar
ggsave(
  filename = "fig_pca_var.png",
  plot     = g_pca_var,
  width    = 5,
  height   = 5,
  dpi      = 300
)

# GRÁFICO 4: Mapa factorial de países según grupo de ingreso

library(ggplot2)

# Coordenadas de los países en CP1 y CP2
coord_ind <- as.data.frame(res_pca$ind$coord[, 1:2])
names(coord_ind) <- c("CP1", "CP2")

coord_ind$ingreso <- base_pca$ingreso
coord_ind$periodo <- base_pca$periodo

# Porcentaje de varianza explicada por CP1 y CP2
var_exp <- res_pca$eig[1:2, 2]  # en porcentaje

g_pca_ingreso_clean <- ggplot(
  coord_ind,
  aes(x = CP1, y = CP2, colour = ingreso)
) +
  # líneas guía en 0
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  # nube de puntos por grupo de ingreso (solo color)
  geom_point(alpha = 0.7, size = 1.7) +
  labs(
    title = "Países en el plano CP1–CP2 según grupo de ingreso",
    x = paste0("CP1 (", round(var_exp[1], 1), "%)"),
    y = paste0("CP2 (", round(var_exp[2], 1), "%)"),
    colour = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    text            = element_text(size = 11),
    legend.position = "bottom"
  )

# Ver el gráfico en el visor
g_pca_ingreso_clean

# Guardar para LaTeX
ggsave(
  filename = "fig_pca_ind_ingreso.png",
  plot     = g_pca_ingreso_clean,
  width    = 8,
  height   = 5,
  dpi      = 300
)


# Objetivo 5 ####
# Clasificación de países a partir de las componentes principales (PCA)

library(dplyr)
library(ggplot2)


# Coordenadas de los países en CP1 y CP2 

coord_ind <- as.data.frame(res_pca$ind$coord[, 1:2])
names(coord_ind) <- c("CP1", "CP2")

coord_ind <- coord_ind %>%
  mutate(
    pais    = base_pca$country,
    iso     = base_pca$iso,
    ingreso = base_pca$ingreso,
    region  = base_pca$region,
    periodo = base_pca$periodo
  )

# K-means sobre CP1 y CP2 (k = 4) 
set.seed(123)

km_pca <- kmeans(
  coord_ind[, c("CP1", "CP2")],
  centers = 4,
  nstart  = 50
)

coord_ind$cluster <- km_pca$cluster

# Definir "perfiles" ordenando los clusters por mortalidad infantil --

base_pca_clust <- base_pca %>%
  mutate(cluster = km_pca$cluster)

orden_clusters <- base_pca_clust %>%
  group_by(cluster) %>%
  summarise(mort_prom = mean(mort_men5, na.rm = TRUE)) %>%
  arrange(desc(mort_prom)) %>%
  mutate(
    perfil = factor(
      cluster,
      levels = cluster,
      labels = c(
        "Perfil 1: desarrollo muy bajo",
        "Perfil 2: desarrollo medio-bajo",
        "Perfil 3: desarrollo medio-alto",
        "Perfil 4: desarrollo muy alto"
      )
    )
  )

# Vector nombrado: cluster -> etiqueta de perfil
vec_perfil <- orden_clusters$perfil
names(vec_perfil) <- orden_clusters$cluster

# Añadir la variable "perfil" a las bases
base_pca_clust <- base_pca_clust %>%
  mutate(perfil = vec_perfil[as.character(cluster)])

coord_ind <- coord_ind %>%
  mutate(perfil = vec_perfil[as.character(cluster)])

# Tabla de promedios por perfil 

resumen_perfiles <- base_pca_clust %>%
  group_by(perfil) %>%
  summarise(
    n             = n(),
    mort_men5     = mean(mort_men5,     na.rm = TRUE),
    esp_vida      = mean(esp_vida,      na.rm = TRUE),
    vac_dpt       = mean(vac_dpt,       na.rm = TRUE),
    saneamiento   = mean(saneamiento,   na.rm = TRUE),
    por_pib_salud = mean(por_pib_salud, na.rm = TRUE),
    usd_salud_pc  = mean(usd_salud_pc,  na.rm = TRUE),
    por_int       = mean(por_int,       na.rm = TRUE),
    pib_pc_usd    = mean(pib_pc_usd,    na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(., 1)))

resumen_perfiles  # revisar en consola

# Distribución de grupos de ingreso dentro de cada perfil 
tabla_ingreso_perfil <- base_pca_clust %>%
  count(perfil, ingreso, name = "n") %>%
  group_by(perfil) %>%
  mutate(prop = 100 * n / sum(n))

tabla_ingreso_perfil  # revisar en consola

# Gráfico: países en el plano CP1–CP2 según perfil 

var_exp <- res_pca$eig[1:2, 2]  # % de varianza explicada por CP1 y CP2

g_pca_perfil <- ggplot(
  coord_ind,
  aes(x = CP1, y = CP2, colour = perfil)
) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_point(alpha = 0.7, size = 1.7) +
  labs(
    title  = "Perfiles de países en el plano CP1–CP2",
    x      = paste0("CP1 (", round(var_exp[1], 1), "%)"),
    y      = paste0("CP2 (", round(var_exp[2], 1), "%)"),
    colour = "Perfil de desarrollo"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    text            = element_text(size = 11),
    legend.position = "bottom"
  )

# Mostrar el gráfico
g_pca_perfil

# Guardar para LaTeX
ggsave(
  filename = "fig_pca_ind_perfil.png",
  plot     = g_pca_perfil,
  width    = 8,
  height   = 5,
  dpi      = 300
)


# Objetivo 6 ####
# Cambios en prevención y salud infantil en 2020–2024
# frente a 2010–2014 y 2015–2019

library(dplyr)
library(ggplot2)

# 1. Base para el análisis de cambios 

base_quinq_cambios <- base_quinq %>%
  filter(
    !is.na(periodo),
    !is.na(ingreso),
    !ingreso %in% c("Aggregates", "Not classified"),
    !is.na(mort_men5),
    !is.na(esp_vida),
    !is.na(vac_dpt),
    !is.na(saneamiento),
    !is.na(por_int)
  )

# Asegurar orden natural de los periodos
base_quinq_cambios <- base_quinq_cambios %>%
  mutate(
    periodo = factor(
      periodo,
      levels = c("2010-2014", "2015-2019", "2020-2024")
    )
  )

# Promedios globales por periodo 

cambios_global <- base_quinq_cambios %>%
  group_by(periodo) %>%
  summarise(
    n             = n(),
    mort_men5     = mean(mort_men5,   na.rm = TRUE),
    esp_vida      = mean(esp_vida,    na.rm = TRUE),
    vac_dpt       = mean(vac_dpt,     na.rm = TRUE),
    saneamiento   = mean(saneamiento, na.rm = TRUE),
    por_int       = mean(por_int,     na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(., 1)))

cambios_global  # para revisar en consola


# Promedios por periodo y grupo de ingreso 

cambios_ingreso <- base_quinq_cambios %>%
  group_by(periodo, ingreso) %>%
  summarise(
    n             = n(),
    mort_men5     = mean(mort_men5,   na.rm = TRUE),
    esp_vida      = mean(esp_vida,    na.rm = TRUE),
    vac_dpt       = mean(vac_dpt,     na.rm = TRUE),
    saneamiento   = mean(saneamiento, na.rm = TRUE),
    por_int       = mean(por_int,     na.rm = TRUE)
  ) %>%
  mutate(across(where(is.numeric), ~ round(., 1))) %>%
  arrange(ingreso, periodo)

cambios_ingreso  # revisar promedios por grupo de ingreso


# Gráfico: tendencia de la mortalidad infantil por ingreso 

g_tend_mort <- ggplot(
  cambios_ingreso,
  aes(x = periodo, y = mort_men5, group = ingreso, colour = ingreso)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  labs(
    x     = "Periodo quinquenal",
    y     = "Mortalidad en menores de 5 años\n(muertes por 1 000 nacidos vivos)",
    title = "Evolución de la mortalidad infantil según grupo de ingreso",
    colour = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    axis.text.x     = element_text(angle = 20, hjust = 1),
    legend.position = "bottom"
  )

# Ver el gráfico
g_tend_mort

# Guardar el gráfico
ggsave(
  filename = "fig_tend_mort_ingreso.png",
  plot     = g_tend_mort,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)


# Gráfico: tendencia de la vacunación DPT por ingreso 

g_tend_dpt <- ggplot(
  cambios_ingreso,
  aes(x = periodo, y = vac_dpt, group = ingreso, colour = ingreso)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  labs(
    x     = "Periodo quinquenal",
    y     = "Cobertura de vacunación DPT (%)",
    title = "Evolución de la vacunación DPT según grupo de ingreso",
    colour = "Grupo de ingreso"
  )+
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    axis.text.x     = element_text(angle = 20, hjust = 1),
    legend.position = "bottom"
  )

# Ver el gráfico
g_tend_dpt

# Guardar el gráfico
ggsave(
  filename = "fig_tend_dpt_ingreso.png",
  plot     = g_tend_dpt,
  width    = 7,
  height   = 4.5,
  dpi      = 300
)











# Objetivo 7 ####
# Modelos de regresión lineal múltiple:
# - Modelo con variables originales
# - Modelo usando componentes principales (CP1 y CP2)

library(dplyr)
library(ggplot2)

# 1. Construir base con CP1 y CP2 --------------------------------------

# Coordenadas de los individuos en las dos primeras componentes
coord_ind <- as.data.frame(res_pca$ind$coord[, 1:2])
names(coord_ind) <- c("CP1", "CP2")

# Aseguramos mismo número de filas (PCA hecho sobre base_pca[, vars_pca])
nrow(coord_ind); nrow(base_pca)

base_pca_lm <- base_pca %>%
  mutate(
    CP1 = coord_ind$CP1,
    CP2 = coord_ind$CP2
  )

# 2. Modelo 1: variables originales ------------------------------------
# Respuesta: mortalidad en menores de 5 años
# Predictores: vacunación, saneamiento, gasto en salud, PIB, Internet

mod_mort_orig <- lm(
  mort_men5 ~ vac_dpt + saneamiento + por_pib_salud +
    usd_salud_pc + por_int + pib_pc_usd,
  data = base_pca_lm
)

summary(mod_mort_orig)  # para revisar en consola

# 3. Modelo 2: componentes principales (CP1 y CP2) ---------------------

mod_mort_pca <- lm(
  mort_men5 ~ CP1 + CP2,
  data = base_pca_lm
)

summary(mod_mort_pca)  # para revisar en consola

# 4. Resumen rápido de R² de ambos modelos -----------------------------

r2_orig  <- summary(mod_mort_orig)$r.squared
r2a_orig <- summary(mod_mort_orig)$adj.r.squared

r2_pca   <- summary(mod_mort_pca)$r.squared
r2a_pca  <- summary(mod_mort_pca)$adj.r.squared

c(
  R2_modelo_original      = r2_orig,
  R2_ajustado_original    = r2a_orig,
  R2_modelo_con_componentes = r2_pca,
  R2_ajustado_con_componentes = r2a_pca
)
# (mira estos valores en la consola para comentarlos en el texto si quieres)


# 5. Data frame para gráficos de ajuste --------------------------------

ajuste_df <- base_pca_lm %>%
  select(mort_men5, ingreso) %>%
  mutate(
    ajuste_orig = fitted(mod_mort_orig),
    ajuste_pca  = fitted(mod_mort_pca)
  )

# 6. Gráfico A: valores observados vs ajustados (modelo original) ------

g_lm_mort_orig <- ggplot(
  ajuste_df,
  aes(x = ajuste_orig, y = mort_men5, colour = ingreso)
) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_point(alpha = 0.7, size = 1.8) +
  coord_equal() +
  labs(
    x     = "Mortalidad estimada (<5 años)\nmodelo con variables originales",
    y     = "Mortalidad observada (<5 años)",
    title = "Ajuste del modelo lineal con variables originales",
    colour = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    legend.position = "bottom",
    axis.text.x     = element_text(angle = 15, hjust = 1)
  )

# Ver el gráfico
g_lm_mort_orig

# Guardar
ggsave(
  filename = "fig_lm_mort_orig_fit.png",
  plot     = g_lm_mort_orig,
  width    = 6,
  height   = 7,
  dpi      = 300
)


# Gráfico B: valores observados vs ajustados (modelo con CP1 y CP2) 

g_lm_mort_pca <- ggplot(
  ajuste_df,
  aes(x = ajuste_pca, y = mort_men5, colour = ingreso)
) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_point(alpha = 0.7, size = 1.8) +
  coord_equal() +
  labs(
    x     = "Mortalidad estimada (<5 años)\nmodelo con CP1 y CP2",
    y     = "Mortalidad observada (<5 años)",
    title = "Ajuste del modelo lineal con componentes principales",
    colour = "Grupo de ingreso"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold"),
    axis.title      = element_text(face = "bold"),
    legend.position = "bottom",
    axis.text.x     = element_text(angle = 15, hjust = 1)
  )

# Ver el gráfico
g_lm_mort_pca

# Guardar
ggsave(
  filename = "fig_lm_mort_pca_fit.png",
  plot     = g_lm_mort_pca,
  width    = 6,
  height   = 7,
  dpi      = 300
)
  

