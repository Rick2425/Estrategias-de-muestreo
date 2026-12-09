# ==============================================================================
# UNIVERSIDAD NACIONAL AGRARIA LA MOLINA - ESTADÍSTICA E INFORMÁTICA
# Curso: Estrategias de Muestreo (Ciclo 2026-2)
# Estudio 04: Diabetes Diagnosticada e Hipertensión Arterial Rural (ENDES 2025)
# Responsable: Fabricio Rodriguez Lopez
# Diseño: Muestreo Aleatorio Estratificado sin Reemplazo (MAE / STSI)
# Estratos (H = 6): Sexo x Grupo Etario (sexo_edad)
# Afijación seleccionada: Óptima de Neyman (n = 1,128; variable guía: diag_diabetes, d = 0.008)
# ==============================================================================

# Instalar paquetes si faltan (ejecutar una sola vez):
# install.packages(c("tidyverse", "readxl", "writexl", "TeachingSampling"))

library(tidyverse)
library(readxl)
library(writexl)
library(TeachingSampling)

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

colores_sexo <- c("Hombre" = "#1D4ED8", "Mujer" = "#E11D48")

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
# FASE 1: CARGA DEL MARCO DEPURADO Y FILTRO ESPECÍFICO F8 (diag_diabetes)
# ==============================================================================
marco_raw <- read_excel(archivo_insumo, sheet = hoja_marco)

marco_est <- marco_raw %>%
  # Filtro F8: Excluye 13 registros con NA (cód. 8 NS/NR) en diag_diabetes -> N = 10,926
  filter(!is.na(diag_diabetes)) %>%
  mutate(
    id_hogar       = as.character(id_hogar),
    departamento   = str_trim(as.character(departamento)),
    sexo           = factor(str_trim(as.character(sexo)), levels = c("Hombre", "Mujer")),
    grupo_edad     = factor(str_trim(as.character(grupo_edad)), levels = c("15-29", "30-59", "60+")),
    sexo_edad      = factor(
      str_trim(as.character(sexo_edad)),
      levels = c("Hombre 15-29", "Hombre 30-59", "Hombre 60+",
                 "Mujer 15-29",  "Mujer 30-59",  "Mujer 60+")
    ),
    region_natural = case_when(
      departamento %in% deptos_costa  ~ "Costa",
      departamento %in% deptos_sierra ~ "Sierra",
      departamento %in% deptos_selva  ~ "Selva",
      TRUE                            ~ NA_character_
    ),
    diag_diabetes        = as.numeric(diag_diabetes),
    hta_medida           = as.numeric(hta_medida),
    pas_prom             = as.numeric(pas_prom),
    medicion_glucosa_12m = as.numeric(medicion_glucosa_12m)
  ) %>%
  arrange(sexo_edad) # Requisito obligatorio para TeachingSampling::S.STSI y E.STSI

stopifnot(
  nrow(marco_est) == 10926,
  sum(is.na(marco_est$sexo_edad)) == 0,
  sum(is.na(marco_est$diag_diabetes)) == 0,
  sum(is.na(marco_est$hta_medida)) == 0,
  sum(is.na(marco_est$pas_prom)) == 0
)

# ==============================================================================
# FASE 2: VALIDACIÓN DEL DISEÑO — ANOVA E ICC (rho) POR SEXO x GRUPO ETARIO
# ==============================================================================
vars_anova <- c("diag_diabetes", "hta_medida", "pas_prom", "imc")

anova_sexo_edad_marco <- calcular_anova_icc(marco_est, "sexo_edad", vars_anova)

# ==============================================================================
# FASE 3: TAMAÑO DE MUESTRA Y AFIJACIÓN ÓPTIMA DE NEYMAN (GUÍA: diag_diabetes)
# ==============================================================================
resumen_estratos <- marco_est %>%
  group_by(sexo_edad, sexo, grupo_edad) %>%
  summarise(
    N_h       = n(),
    W_h       = n() / nrow(marco_est),
    prev_diab = mean(diag_diabetes),
    sd_diab   = sd(diag_diabetes),
    var_diab  = var(diag_diabetes),
    prev_hta  = mean(hta_medida),
    media_pas = mean(pas_prom),
    .groups   = "drop"
  )

N_h  <- resumen_estratos$N_h
N    <- sum(N_h)
W_h  <- resumen_estratos$W_h
S_h  <- resumen_estratos$sd_diab
S2_h <- resumen_estratos$var_diab

alfa  <- 0.05
Z     <- qnorm(1 - alfa / 2)
d     <- 0.008                  # Error absoluto máximo admisible (±0.8 pp)
V_obj <- (d / Z)^2

sum_W_S     <- sum(W_h * S_h)
sum_W_S2    <- sum(W_h * S2_h)
S2_diab_pop <- var(marco_est$diag_diabetes)

# Comparación de tamaños muestrales (MAS vs. Proporcional vs. Neyman)
n_mas   <- ceiling((N * Z^2 * S2_diab_pop) / ((N - 1) * d^2 + Z^2 * S2_diab_pop))
n_prop  <- ceiling(sum_W_S2 / (V_obj + (1 / N) * sum_W_S2))
n_total <- ceiling((sum_W_S^2) / (V_obj + (1 / N) * sum_W_S2)) # Neyman (n = 1,128)

tabla_resumen_disenos <- tibble(
  Metodo              = c("MAS (Referencia)", "MAE Proporcional (Referencia)", "MAE Neyman (Seleccionado)"),
  n_total             = c(n_mas, n_prop, n_total),
  Ahorro_n_vs_MAS_pct = round(100 * (1 - n_total / n_mas), 1),
  Error_Absoluto_d    = d
)

# Reparto óptimo de Neyman (ajuste por redondeo en estrato de mayor muestra)
n_exacto <- n_total * (N_h * S_h) / sum(N_h * S_h)
n_h      <- round(n_exacto)
n_h[which.max(n_h)] <- n_h[which.max(n_h)] + (n_total - sum(n_h))
stopifnot(sum(n_h) == n_total)

tabla_afijacion <- resumen_estratos %>%
  mutate(
    W_h       = round(W_h, 4),
    prev_diab = round(prev_diab, 4),
    sd_diab   = round(sd_diab, 4),
    var_diab  = round(var_diab, 4),
    prev_hta  = round(prev_hta, 4),
    media_pas = round(media_pas, 2),
    n_exacto  = round(n_exacto, 2),
    n_h       = as.integer(n_h),
    f_h       = round(n_h / N_h, 4)
  )

# ==============================================================================
# FASE 4: SELECCIÓN MUESTRAL (S.STSI) Y ESTIMACIÓN DE PARÁMETROS (E.STSI)
# ==============================================================================
set.seed(2026)
sam     <- as.vector(S.STSI(marco_est$sexo_edad, N_h, n_h))
muestra <- marco_est[sam, ]

vars_estudio <- tibble(
  Variable    = c("diag_diabetes", "hta_medida", "pas_prom"),
  Descripcion = c(
    "Diabetes mellitus diagnosticada",
    "Hipertensión arterial medida (>=140/90)",
    "Presión arterial sistólica promedio (mmHg)"
  ),
  Tipo        = c("Proporcion", "Proporcion", "Media")
)

estima <- muestra %>%
  select(all_of(vars_estudio$Variable)) %>%
  mutate(across(everything(), as.numeric)) %>%
  as.data.frame()

est_totales <- E.STSI(muestra$sexo_edad, N_h, n_h, estima)

generar_tabla_estimaciones <- function(var_nombre, desc_var, tipo_var, objeto_est, marco_df, N_vec, Z_val) {
  mat          <- objeto_est[, , var_nombre]
  N_tot        <- sum(N_vec)
  H            <- length(N_vec)
  estratos_nom <- levels(marco_df$sexo_edad)

  # A) Estimación por estrato (columnas 1..H) -> y_bar_h = t_hat_h / N_h
  t_hat_h <- as.numeric(mat[1, 1:H])
  se_t_h  <- as.numeric(mat[2, 1:H])
  cve_h   <- as.numeric(mat[3, 1:H])
  deff_h  <- as.numeric(mat[4, 1:H])

  est_h <- t_hat_h / N_vec
  ee_h  <- se_t_h / N_vec

  reales_h <- marco_df %>%
    group_by(sexo_edad) %>%
    summarise(real = mean(.data[[var_nombre]]), .groups = "drop") %>%
    pull(real)

  df_estratos <- tibble(
    Diseno         = "MAE Neyman Sexo x Edad (n=1128)",
    Variable       = var_nombre,
    Descripcion    = desc_var,
    Tipo           = tipo_var,
    Nivel          = estratos_nom,
    Param_Marco    = round(reales_h, 4),
    Estimador      = round(est_h, 4),
    Error_Estandar = round(ee_h, 4),
    CV_pct         = round(cve_h, 2),
    Precision_INEI = clasificar_precision_inei(cve_h),
    IC95_Inf       = round(est_h - Z_val * ee_h, 4),
    IC95_Sup       = round(est_h + Z_val * ee_h, 4),
    DEFF           = round(deff_h, 4)
  )

  # B) Estimación global poblacional (columna H + 1) -> y_bar_U = t_hat / N
  est_tot  <- as.numeric(mat[1, H + 1]) / N_tot
  ee_tot   <- as.numeric(mat[2, H + 1]) / N_tot
  cve_tot  <- as.numeric(mat[3, H + 1])
  deff_tot <- as.numeric(mat[4, H + 1])

  df_total <- tibble(
    Diseno         = "MAE Neyman Sexo x Edad (n=1128)",
    Variable       = var_nombre,
    Descripcion    = desc_var,
    Tipo           = tipo_var,
    Nivel          = "Total Poblacional",
    Param_Marco    = round(mean(marco_df[[var_nombre]]), 4),
    Estimador      = round(est_tot, 4),
    Error_Estandar = round(ee_tot, 4),
    CV_pct         = round(cve_tot, 2),
    Precision_INEI = clasificar_precision_inei(cve_tot),
    IC95_Inf       = round(est_tot - Z_val * ee_tot, 4),
    IC95_Sup       = round(est_tot + Z_val * ee_tot, 4),
    DEFF           = round(deff_tot, 4)
  )

  bind_rows(df_estratos, df_total)
}

tabla_estimaciones <- pmap_dfr(
  list(vars_estudio$Variable, vars_estudio$Descripcion, vars_estudio$Tipo),
  ~ generar_tabla_estimaciones(..1, ..2, ..3, est_totales, marco_est, N_h, Z)
) %>%
  mutate(Cubre_Param = if_else(Param_Marco >= IC95_Inf & Param_Marco <= IC95_Sup, "Si", "No"))

tabla_estimaciones_global <- tabla_estimaciones %>% filter(Nivel == "Total Poblacional")

# ANOVA unifactorial por sexo_edad en la muestra extraída (n = 1,128)
anova_sexo_edad_muestra <- calcular_anova_icc(muestra, "sexo_edad", vars_anova)

# ==============================================================================
# FASE 5: ESTADÍSTICA DESCRIPTIVA Y GRÁFICOS DEPURADOS (BARRAS Y BOXPLOT)
# ==============================================================================
tabla_desc_estrato <- muestra %>%
  group_by(sexo_edad, sexo, grupo_edad) %>%
  summarise(
    n_h            = n(),
    Diabetes_pct   = round(100 * mean(diag_diabetes), 2),
    HTA_med_pct    = round(100 * mean(hta_medida), 1),
    Glucosa12m_pct = round(100 * mean(medicion_glucosa_12m, na.rm = TRUE), 1),
    PAS_media      = round(mean(pas_prom), 2),
    PAS_de         = round(sd(pas_prom), 2),
    PAS_mediana    = round(median(pas_prom), 2),
    .groups        = "drop"
  )

# Figura 1: Barras agrupadas de Prevalencia de Diabetes Diagnosticada por Edad y Sexo
g1 <- ggplot(tabla_desc_estrato, aes(x = grupo_edad, y = Diabetes_pct, fill = sexo)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.2f%%", Diabetes_pct)),
            position = position_dodge(width = 0.72), vjust = -0.45, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = colores_sexo) +
  scale_y_continuous(limits = c(0, max(tabla_desc_estrato$Diabetes_pct) + 2.5)) +
  labs(
    title    = "Prevalencia de Diabetes Diagnosticada (diag_diabetes) por Grupo Etario y Sexo",
    subtitle = paste0("Muestra Estratificada con Afijación de Neyman (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Grupo Etario (años)",
    y        = "Prevalencia (%)",
    fill     = "Sexo",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E4_Fig1_Barras_Diabetes_Sexo_Edad.png", g1, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 2: Barras agrupadas de Prevalencia de Hipertensión Arterial Medida por Edad y Sexo
g2 <- ggplot(tabla_desc_estrato, aes(x = grupo_edad, y = HTA_med_pct, fill = sexo)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f%%", HTA_med_pct)),
            position = position_dodge(width = 0.72), vjust = -0.45, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = colores_sexo) +
  scale_y_continuous(limits = c(0, max(tabla_desc_estrato$HTA_med_pct) + 8)) +
  labs(
    title    = "Prevalencia de Hipertensión Arterial Medida (hta_medida) por Grupo Etario y Sexo",
    subtitle = paste0("Muestra Estratificada con Afijación de Neyman (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Grupo Etario (años)",
    y        = "Prevalencia (%)",
    fill     = "Sexo",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E4_Fig2_Barras_HTA_Sexo_Edad.png", g2, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 3: Boxplot de Presión Arterial Sistólica por Grupo Etario y Sexo
g3 <- ggplot(muestra, aes(x = grupo_edad, y = pas_prom, fill = sexo)) +
  geom_boxplot(alpha = 0.85, width = 0.65, outlier.size = 1.4, outlier.alpha = 0.75) +
  geom_hline(yintercept = 140, linetype = "dashed", color = "#B91C1C", linewidth = 0.8) +
  annotate("text", x = 0.55, y = 143.5, label = "Umbral HTA (140 mmHg)",
           color = "#B91C1C", fontface = "bold", size = 3.2, hjust = 0) +
  scale_fill_manual(values = colores_sexo) +
  labs(
    title    = "Presión Arterial Sistólica (pas_prom) por Grupo Etario y Sexo",
    subtitle = paste0("Muestra Estratificada con Afijación de Neyman (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Grupo Etario (años)",
    y        = "Presión arterial sistólica promedio (mmHg)",
    fill     = "Sexo",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E4_Fig3_Boxplot_PAS_Sexo_Edad.png", g3, width = 9, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# FASE 6: EXPORTACIÓN DE RESULTADOS A EXCEL EN LA CARPETA ACTUAL
# ==============================================================================
write_xlsx(
  list(
    "01_Resumen_Disenos"     = tabla_resumen_disenos,
    "02_Afijacion_Neyman"    = tabla_afijacion,
    "03_ANOVA_Marco_N"       = anova_sexo_edad_marco,
    "04_Estimadores_Global"  = tabla_estimaciones_global,
    "05_Estimadores_Detalle" = tabla_estimaciones,
    "06_Descriptivo_Estrato" = tabla_desc_estrato,
    "07_ANOVA_Muestra_n1128" = anova_sexo_edad_muestra,
    "08_Muestra_Neyman_1128" = muestra
  ),
  path = "Resultados_04_MAE_Diabetes_HTA.xlsx"
)

cat("\n=== ESTUDIO 04 (MAE NEYMAN: DIABETES E HTA) EJECUTADO CORRECTAMENTE ===\n")
print(tabla_resumen_disenos)
print(tabla_afijacion %>% select(sexo_edad, N_h, W_h, prev_diab, sd_diab, n_h, f_h))
print(tabla_estimaciones_global %>% select(Variable, Param_Marco, Estimador, Error_Estandar, CV_pct, Precision_INEI, DEFF, Cubre_Param), width = Inf)
