# ==============================================================================
# UNIVERSIDAD NACIONAL AGRARIA LA MOLINA - ESTADÍSTICA E INFORMÁTICA
# Curso: Estrategias de Muestreo (Ciclo 2026-2)
# Estudio 03: Consumo de Tabaco Rural por Conglomerados (ENDES 2025)
# Responsable: Felipe Farro Ochoa
# Diseño: Muestreo por Conglomerados en 1 Etapa (UPM: conglomerado | Y: fumo_12m)
# Tamaño muestral: m = 83 conglomerados (E = 0.025, 95% de confianza)
# ==============================================================================

# Instalar paquetes si faltan (ejecutar una sola vez):
# install.packages(c("tidyverse", "readxl", "writexl", "survey"))

library(tidyverse)
library(readxl)
library(writexl)
library(survey)

# ==============================================================================
# FASE 0: INSUMO ÚNICO LOCAL Y FUNCIONES HOMOGENEIZADAS DEL GRUPO
# ==============================================================================
# Todos los scripts trabajan directamente en la carpeta donde se encuentran
# junto al archivo insumo "02_marco_rural_depurado_2025.xlsx".
# En RStudio: Session -> Set Working Directory -> To Source File Location.

archivo_insumo <- "02_marco_rural_depurado_2025.xlsx"
hoja_marco     <- "03_Marco_Rural_Dep"

if (!file.exists(archivo_insumo)) {
  stop(
    "No se encontró '", archivo_insumo, "' en el directorio actual (", getwd(), ").\n",
    "En RStudio ve a: Session -> Set Working Directory -> To Source File Location."
  )
}

# Clasificación territorial rural homogénea del equipo (Ancash y Arequipa rurales -> Sierra)
deptos_costa  <- c("Tumbes", "Piura", "Lambayeque", "La Libertad",
                   "Lima", "Ica", "Moquegua", "Tacna")
deptos_sierra <- c("Cajamarca", "Ancash", "Áncash", "Huanuco", "Huánuco", "Pasco",
                   "Junin", "Junín", "Huancavelica", "Ayacucho", "Apurimac",
                   "Apurímac", "Cusco", "Puno", "Arequipa")
deptos_selva  <- c("Amazonas", "Loreto", "San Martin", "San Martín",
                   "Ucayali", "Madre de Dios")

clasificar_precision_inei <- function(cv_pct) {
  case_when(
    is.na(cv_pct) | is.infinite(cv_pct) ~ "No calculable",
    cv_pct < 5                          ~ "Muy buena",
    cv_pct < 10                         ~ "Buena",
    cv_pct < 15                         ~ "Aceptable",
    TRUE                                ~ "Referencial"
  )
}

calcular_anova_icc <- function(datos, col_grupo, vars_y) {
  map_dfr(vars_y, function(v) {
    sub <- datos %>%
      select(g = all_of(col_grupo), y = all_of(v)) %>%
      drop_na() %>%
      mutate(g = as.factor(g), y = as.numeric(y))

    N_obs <- nrow(sub)
    K_grp <- nlevels(sub$g)
    ni    <- as.numeric(table(sub$g))
    n0    <- (N_obs - sum(ni^2) / N_obs) / (K_grp - 1)

    mod   <- aov(y ~ g, data = sub)
    tab   <- summary(mod)[[1]]
    sc_e  <- tab[1, "Sum Sq"];  gl_e <- tab[1, "Df"]; cm_e <- tab[1, "Mean Sq"]
    sc_d  <- tab[2, "Sum Sq"];  gl_d <- tab[2, "Df"]; cm_d <- tab[2, "Mean Sq"]
    f_val <- tab[1, "F value"]; p_val <- tab[1, "Pr(>F)"]

    eta2_pct <- 100 * sc_e / (sc_e + sc_d)
    icc_rho  <- (cm_e - cm_d) / (cm_e + (n0 - 1) * cm_d)

    tibble(
      Variable  = v,
      Agrupador = col_grupo,
      K_grupos  = K_grp,
      N         = N_obs,
      SC_Entre  = round(sc_e, 2),
      gl_Entre  = gl_e,
      CM_Entre  = round(cm_e, 2),
      SC_Dentro = round(sc_d, 2),
      gl_Dentro = gl_d,
      CM_Dentro = round(cm_d, 2),
      F_estad   = round(f_val, 2),
      p_valor   = signif(p_val, 3),
      Eta2_pct  = round(eta2_pct, 2),
      n0        = round(n0, 2),
      ICC_rho   = round(icc_rho, 4)
    )
  })
}

colores_region <- c("Costa" = "#E05A47", "Sierra" = "#457B9D", "Selva" = "#2A9D8F")
colores_sexo   <- c("Hombre" = "#1D4ED8", "Mujer" = "#E11D48")

tema_proyecto <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 12.5, color = "#0F172A"),
      plot.subtitle    = element_text(size = 9.5, color = "#475569", margin = margin(b = 10)),
      plot.caption     = element_text(size = 8.5, color = "#64748B", hjust = 0),
      axis.title       = element_text(face = "bold", color = "#1E293B"),
      axis.text        = element_text(color = "#334155"),
      legend.title     = element_text(face = "bold", size = 10),
      legend.position  = "bottom",
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.4)
    )
}

# ==============================================================================
# FASE 1: CARGA DEL MARCO DEPURADO Y FILTRO ESPECÍFICO F8 (fumo_12m)
# ==============================================================================
df_raw <- read_excel(archivo_insumo, sheet = hoja_marco)

marco <- df_raw %>%
  mutate(
    id_hogar       = as.character(id_hogar),
    departamento   = str_trim(as.character(departamento)),
    sexo           = factor(str_trim(as.character(sexo)), levels = c("Hombre", "Mujer")),
    grupo_edad     = factor(str_trim(as.character(grupo_edad)), levels = c("15-29", "30-59", "60+")),
    region_natural = case_when(
      departamento %in% deptos_costa  ~ "Costa",
      departamento %in% deptos_sierra ~ "Sierra",
      departamento %in% deptos_selva  ~ "Selva",
      TRUE                            ~ NA_character_
    ),
    region_natural = factor(region_natural, levels = c("Costa", "Sierra", "Selva")),
    fumo_12m       = as.numeric(fumo_12m),
    alcohol_12m    = as.numeric(alcohol_12m)
  ) %>%
  # Filtro F8: Validez en variable respuesta fumo_12m (excluye 3 casos NS/NR)
  filter(!is.na(conglomerado), !is.na(fumo_12m))

stopifnot(
  nrow(marco) == 10936,
  sum(is.na(marco$region_natural)) == 0
)

# Parámetros poblacionales del marco de conglomerados
N_cong <- n_distinct(marco$conglomerado)   # 844 conglomerados (UPM)
M0     <- nrow(marco)                      # 10,936 personas
P_real <- mean(marco$fumo_12m)             # 0.149963 (15.00%)
T_real <- sum(marco$fumo_12m)              # 1,640 fumadores

cong_df <- marco %>%
  group_by(conglomerado) %>%
  summarise(
    M_i    = n(),
    Y_i    = sum(fumo_12m),
    p_i    = mean(fumo_12m),
    region = first(region_natural),
    dep    = first(departamento),
    .groups = "drop"
  ) %>%
  arrange(conglomerado)

M_bar <- mean(cong_df$M_i)
S_M   <- sd(cong_df$M_i)

# ==============================================================================
# FASE 2: VALIDACIÓN DEL AGRUPAMIENTO — ANOVA UNIFACTORIAL E ICC (rho)
# ==============================================================================
vars_anova <- c("fumo_12m", "alcohol_12m", "tiene_seguro", "seguro_sis",
                "exceso_peso", "pas_prom")

tabla_anova_congl <- calcular_anova_icc(marco, "conglomerado", vars_anova)

# ==============================================================================
# FASE 3: DETERMINACIÓN DEL TAMAÑO DE MUESTRA (m CONGLOMERADOS)
# ==============================================================================
Z  <- 1.96
E  <- 0.025
V0 <- (E / Z)^2

# Varianza poblacional de residuales de razón S_r^2
S_r2_pop <- sum((cong_df$Y_i - P_real * cong_df$M_i)^2) / (N_cong - 1)

# Fórmula exacta de conglomerados 1 etapa con corrección por población finita
m_exact <- S_r2_pop / ((M_bar^2) * V0 + S_r2_pop / N_cong)
m_sel   <- ceiling(m_exact)   # 83 conglomerados

# Referencia MAS equivalente (personas) y comparación teórica
n_mas_ref <- ceiling((M0 * Z^2 * P_real * (1 - P_real)) / ((M0 - 1) * E^2 + Z^2 * P_real * (1 - P_real)))
icc_fumo  <- tabla_anova_congl %>% filter(Variable == "fumo_12m") %>% pull(ICC_rho)
deff_teo  <- 1 + (M_bar - 1) * icc_fumo

tabla_resumen_diseno <- tibble(
  Parametro = c(
    "Total conglomerados en marco (N_UPM)",
    "Total adultos rurales válidos (M0)",
    "Tamaño medio por conglomerado (M_bar)",
    "Desviación estándar de M_i (S_M)",
    "Prevalencia real de tabaco en marco (P)",
    "ICC poblacional en conglomerados (rho)",
    "DEFF teórico (1 etapa)",
    "Tamaño muestral MAS de referencia (personas)",
    "Conglomerados seleccionados (m)",
    "Fracción de muestreo de UPM (f = m / N_UPM)"
  ),
  Valor = c(
    N_cong, M0, round(M_bar, 4), round(S_M, 4), round(P_real, 4),
    round(icc_fumo, 4), round(deff_teo, 4), n_mas_ref, m_sel, round(m_sel / N_cong, 4)
  )
)

# ==============================================================================
# FASE 4: SELECCIÓN ALEATORIA (m = 83 UPM) Y ESTIMACIÓN (RAZÓN, HT Y SURVEY)
# ==============================================================================
set.seed(2026)
cong_elegidos <- sample(cong_df$conglomerado, size = m_sel, replace = FALSE)

muestra <- marco %>%
  filter(conglomerado %in% cong_elegidos) %>%
  mutate(N_fpc = N_cong)

vars_estudio <- tibble(
  Variable = c("fumo_12m", "alcohol_12m", "tiene_seguro", "seguro_sis",
               "exceso_peso", "hta_medida", "pas_prom", "imc"),
  Descripcion = c(
    "Consumo de tabaco últimos 12 meses",
    "Consumo de alcohol últimos 12 meses",
    "Afiliación a seguro de salud",
    "Afiliación al Seguro Integral de Salud (SIS)",
    "Exceso de peso (IMC >= 25)",
    "Hipertensión arterial medida (>=140/90)",
    "Presión arterial sistólica promedio (mmHg)",
    "Índice de masa corporal (kg/m²)"
  ),
  Tipo = c(rep("Proporcion", 6), "Media", "Media")
)

evaluar_conglomerado_1etapa <- function(df_marco, df_muestra, var_col, desc_var, tipo_var, N_tot, m_tot) {
  sub_m <- df_marco %>% filter(!is.na(.data[[var_col]]))
  sub_s <- df_muestra %>% filter(!is.na(.data[[var_col]]))

  M0_v   <- nrow(sub_m)
  real_p <- mean(sub_m[[var_col]])

  g_s <- sub_s %>%
    group_by(conglomerado) %>%
    summarise(M_i = n(), Y_i = sum(.data[[var_col]]), .groups = "drop")

  n_pers  <- sum(g_s$M_i)
  y_sum   <- sum(g_s$Y_i)
  m_bar_s <- n_pers / m_tot

  # Estimador de Razón (P_hat_R / Y_bar_R)
  est_R  <- y_sum / n_pers
  sr2    <- sum((g_s$Y_i - est_R * g_s$M_i)^2) / (m_tot - 1)
  fpc_n  <- 1 - (m_tot / N_tot)
  var_R  <- fpc_n * (1 / (m_tot * (m_bar_s^2))) * sr2
  se_R   <- sqrt(var_R)
  cv_pct <- (se_R / est_R) * 100
  t_crit <- qt(0.975, df = m_tot - 1)
  ic_inf <- est_R - t_crit * se_R
  ic_sup <- est_R + t_crit * se_R

  # Estimador de Horvitz-Thompson (T_hat_HT y P_hat_HT)
  pi_i    <- m_tot / N_tot
  T_HT    <- y_sum / pi_i
  P_HT    <- T_HT / M0_v
  var_THT <- (N_tot^2) * fpc_n * (var(g_s$Y_i) / m_tot)
  se_THT  <- sqrt(var_THT)

  # Varianza MAS equivalente y DEFF
  fpc_m <- 1 - (n_pers / M0_v)
  es_binaria <- all(sub_m[[var_col]] %in% c(0, 1))
  v_srs <- if (es_binaria) {
    fpc_m * (est_R * (1 - est_R)) / (n_pers - 1)
  } else {
    fpc_m * (var(sub_s[[var_col]]) / n_pers)
  }

  deff  <- var_R / v_srs
  rho_s <- (deff - 1) / (m_bar_s - 1)

  tibble(
    Diseno         = paste0("Conglomerados 1 Etapa (m=", m_tot, ", n=", n_pers, ")"),
    Variable       = var_col,
    Descripcion    = desc_var,
    Tipo           = tipo_var,
    Param_Marco    = round(real_p, 4),
    Estimador      = round(est_R, 4),
    Error_Estandar = round(se_R, 4),
    CV_pct         = round(cv_pct, 2),
    Precision_INEI = clasificar_precision_inei(cv_pct),
    IC95_Inf       = round(ic_inf, 4),
    IC95_Sup       = round(ic_sup, 4),
    DEFF           = round(deff, 2),
    ICC_muestral   = round(rho_s, 4),
    Total_HT       = round(T_HT, 1),
    EE_Total_HT    = round(se_THT, 1),
    Est_HT         = round(P_HT, 4),
    Cubre_Param    = if_else(ic_inf <= real_p & real_p <= ic_sup, "Si", "No")
  )
}

tabla_resultados <- pmap_dfr(
  list(vars_estudio$Variable, vars_estudio$Descripcion, vars_estudio$Tipo),
  ~ evaluar_conglomerado_1etapa(marco, muestra, ..1, ..2, ..3, N_cong, m_sel)
)

# Verificación oficial con el paquete `survey`
diseno_svy <- svydesign(ids = ~conglomerado, fpc = ~N_fpc, data = muestra)
est_svy    <- svymean(~fumo_12m, diseno_svy, deff = TRUE)
ic_svy     <- confint(est_svy, df = degf(diseno_svy))

verificacion_survey <- tibble(
  Variable     = "fumo_12m",
  Est_survey   = round(as.numeric(coef(est_svy)), 4),
  EE_survey    = round(as.numeric(SE(est_svy)), 4),
  IC95_Inf_svy = round(ic_svy[1, 1], 4),
  IC95_Sup_svy = round(ic_svy[1, 2], 4),
  DEFF_survey  = round(as.numeric(deff(est_svy)), 2)
)

# ==============================================================================
# FASE 5: ESTADÍSTICA DESCRIPTIVA Y GRÁFICOS DEPURADOS (BOXPLOT Y BARRAS)
# ==============================================================================
tabla_reg_sexo <- muestra %>%
  group_by(region_natural, sexo) %>%
  summarise(
    conglomerados = n_distinct(conglomerado),
    personas      = n(),
    fumadores     = sum(fumo_12m),
    prev_tabaco   = round(mean(fumo_12m) * 100, 1),
    prev_alcohol  = round(mean(alcohol_12m, na.rm = TRUE) * 100, 1),
    prev_seguro   = round(mean(tiene_seguro) * 100, 1),
    .groups       = "drop"
  )

tabla_edad_reg <- muestra %>%
  group_by(grupo_edad, region_natural) %>%
  summarise(
    personas    = n(),
    fumadores   = sum(fumo_12m),
    prev_tabaco = round(mean(fumo_12m) * 100, 1),
    .groups     = "drop"
  )

s_cong_plot <- muestra %>%
  group_by(conglomerado, region_natural) %>%
  summarise(
    M_i     = n(),
    p_i_pct = mean(fumo_12m) * 100,
    .groups = "drop"
  )

# Figura 1: Boxplot + puntos de Prevalencia de Consumo de Tabaco por Conglomerado y Región
g1 <- ggplot(s_cong_plot, aes(x = region_natural, y = p_i_pct, fill = region_natural)) +
  geom_boxplot(width = 0.48, alpha = 0.85, outlier.shape = NA) +
  geom_jitter(width = 0.14, size = 1.9, alpha = 0.65, color = "#1E293B") +
  geom_hline(yintercept = mean(muestra$fumo_12m) * 100, linetype = "dashed", color = "#B91C1C", linewidth = 0.8) +
  geom_hline(yintercept = P_real * 100, linetype = "dotted", color = "#0F172A", linewidth = 0.8) +
  annotate("text", x = 3.45, y = mean(muestra$fumo_12m) * 100 + 2.2,
           label = sprintf("Media muestral: %.1f%%", mean(muestra$fumo_12m) * 100),
           color = "#B91C1C", fontface = "bold", size = 3.1, hjust = 1) +
  scale_fill_manual(values = colores_region) +
  labs(
    title    = "Prevalencia de Consumo de Tabaco (fumo_12m) por Conglomerado y Región Natural",
    subtitle = paste0("Muestra por Conglomerados en 1 Etapa (m = ", m_sel, " UPM; n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Región Natural Rural",
    y        = "Prevalencia en el conglomerado (%)",
    caption  = "Línea roja discontinua: estimación muestral; línea negra punteada: parámetro del marco rural (15.0%)."
  ) +
  tema_proyecto() +
  theme(legend.position = "none")

ggsave("E3_Fig1_Boxplot_Tabaco_Conglomerado_Region.png", g1, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 2: Barras agrupadas de Prevalencia de Consumo de Tabaco por Región Natural y Sexo
g2 <- ggplot(tabla_reg_sexo, aes(x = region_natural, y = prev_tabaco, fill = sexo)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f%%", prev_tabaco)),
            position = position_dodge(width = 0.72), vjust = -0.45, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = colores_sexo) +
  scale_y_continuous(limits = c(0, max(tabla_reg_sexo$prev_tabaco) + 12)) +
  labs(
    title    = "Prevalencia de Consumo de Tabaco (fumo_12m) por Región Natural y Sexo",
    subtitle = paste0("Muestra por Conglomerados en 1 Etapa (m = ", m_sel, " UPM; n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Región Natural Rural",
    y        = "Prevalencia (%)",
    fill     = "Sexo",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E3_Fig2_Barras_Tabaco_Region_Sexo.png", g2, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 3: Barras agrupadas de Prevalencia de Consumo de Tabaco por Grupo Etario y Región
g3 <- ggplot(tabla_edad_reg, aes(x = grupo_edad, y = prev_tabaco, fill = region_natural)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.68, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f%%", prev_tabaco)),
            position = position_dodge(width = 0.78), vjust = -0.45, size = 3.1, fontface = "bold") +
  scale_fill_manual(values = colores_region) +
  scale_y_continuous(limits = c(0, max(tabla_edad_reg$prev_tabaco) + 10)) +
  labs(
    title    = "Prevalencia de Consumo de Tabaco (fumo_12m) por Grupo Etario y Región Natural",
    subtitle = paste0("Muestra por Conglomerados en 1 Etapa (m = ", m_sel, " UPM; n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Grupo Etario (años)",
    y        = "Prevalencia (%)",
    fill     = "Región Natural",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E3_Fig3_Barras_Tabaco_Edad_Region.png", g3, width = 9, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# FASE 6: EXPORTACIÓN DE RESULTADOS A EXCEL EN LA CARPETA ACTUAL
# ==============================================================================
write_xlsx(
  list(
    "01_Resumen_Diseno"        = tabla_resumen_diseno,
    "02_ANOVA_Conglom_N"       = tabla_anova_congl,
    "03_Estimadores_Congl"     = tabla_resultados,
    "04_Verificacion_Survey"   = verificacion_survey,
    "05_Desc_Region_Sexo"      = tabla_reg_sexo,
    "06_Desc_Edad_Region"      = tabla_edad_reg,
    "07_Conglomerados_Muestra" = s_cong_plot,
    "08_Muestra_Conglomerados" = muestra
  ),
  path = "Resultados_03_Conglomerados_Tabaco.xlsx"
)

cat("\n=== ESTUDIO 03 (CONGLOMERADOS 1 ETAPA: CONSUMO DE TABACO) EJECUTADO CORRECTAMENTE ===\n")
print(tabla_resumen_diseno)
print(tabla_resultados %>% select(Variable, Param_Marco, Estimador, Error_Estandar, CV_pct, Precision_INEI, DEFF, Cubre_Param), width = Inf)
print(verificacion_survey)
