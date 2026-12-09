# ==============================================================================
# UNIVERSIDAD NACIONAL AGRARIA LA MOLINA - ESTADÍSTICA E INFORMÁTICA
# Curso: Estrategias de Muestreo (Ciclo 2026-2)
# Estudio 02: Estimación del IMC y Perímetro Abdominal según Altitud (ENDES 2025)
# Responsable: Abel Cruzado Flores
# Diseño: Muestreo Aleatorio Estratificado sin Reemplazo (MAE / STSI)
# Estratos (H = 3): Pisos Altitudinales (<1000 m, 1000-2499 m, >=2500 msnm)
# Afijación seleccionada: Proporcional (n = 492; variable guía: imc, er = 1.5%)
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

colores_altitud <- c(
  "Bajo (<1000 m)"      = "#E05A47",
  "Medio (1000-2499 m)" = "#2A9D8F",
  "Alto (>=2500 m)"     = "#457B9D"
)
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
# FASE 1: CARGA DEL MARCO DEPURADO Y DEFINICIÓN DE ESTRATOS POR ALTITUD (msnm)
# ==============================================================================
marco_raw <- read_excel(archivo_insumo, sheet = hoja_marco)

marco_est <- marco_raw %>%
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
    estrato_altitud = case_when(
      altitud_msnm < 1000                        ~ "Bajo (<1000 m)",
      altitud_msnm >= 1000 & altitud_msnm < 2500 ~ "Medio (1000-2499 m)",
      altitud_msnm >= 2500                       ~ "Alto (>=2500 m)"
    ),
    estrato_altitud = factor(
      estrato_altitud,
      levels = c("Bajo (<1000 m)", "Medio (1000-2499 m)", "Alto (>=2500 m)")
    ),
    obes_abd_idf = as.integer(
      (sexo == "Hombre" & perimetro_abd_cm >= 94) |
      (sexo == "Mujer"  & perimetro_abd_cm >= 80)
    )
  ) %>%
  arrange(estrato_altitud) # Requisito obligatorio para TeachingSampling::S.STSI y E.STSI

stopifnot(
  nrow(marco_est) == 10939,
  sum(is.na(marco_est$estrato_altitud)) == 0,
  sum(is.na(marco_est$imc)) == 0,
  sum(is.na(marco_est$perimetro_abd_cm)) == 0
)

# ==============================================================================
# FASE 2: VALIDACIÓN DEL DISEÑO — ANOVA E ICC (rho) POR PISO ALTITUDINAL
# ==============================================================================
vars_anova <- c("imc", "perimetro_abd_cm", "exceso_peso", "obesidad", "obes_abd_idf")

anova_altitud_marco <- calcular_anova_icc(marco_est, "estrato_altitud", vars_anova)

# ==============================================================================
# FASE 3: TAMAÑO DE MUESTRA Y AFIJACIÓN PROPORCIONAL (VARIABLE GUÍA: imc)
# ==============================================================================
resumen_estratos <- marco_est %>%
  group_by(estrato_altitud) %>%
  summarise(
    N_h       = n(),
    W_h       = n() / nrow(marco_est),
    IMC_mean  = mean(imc),
    IMC_sd    = sd(imc),
    IMC_var   = var(imc),
    PABD_mean = mean(perimetro_abd_cm),
    PABD_sd   = sd(perimetro_abd_cm),
    EXC_pct   = 100 * mean(exceso_peso),
    OBES_pct  = 100 * mean(obesidad),
    .groups   = "drop"
  )

N_h  <- resumen_estratos$N_h
N    <- sum(N_h)
W_h  <- resumen_estratos$W_h
S_h  <- resumen_estratos$IMC_sd
S2_h <- resumen_estratos$IMC_var

alfa  <- 0.05
Z     <- qnorm(1 - alfa / 2)
er    <- 0.015                     # Error relativo máximo admisible (1.5%)
d_imc <- er * mean(marco_est$imc)  # Error absoluto admisible en kg/m²
V_obj <- (d_imc / Z)^2             # Varianza objetivo de la media muestral

# Comparación de tamaños muestrales (MAS vs. Proporcional vs. Neyman)
S2_imc_pop <- var(marco_est$imc)
sum_W_S2   <- sum(W_h * S2_h)
sum_W_S    <- sum(W_h * S_h)

n_mas   <- ceiling((N * Z^2 * S2_imc_pop) / ((N - 1) * d_imc^2 + Z^2 * S2_imc_pop))
n_total <- ceiling(sum_W_S2 / (V_obj + (1 / N) * sum_W_S2))          # Proporcional (seleccionado)
n_ney   <- ceiling((sum_W_S^2) / (V_obj + (1 / N) * sum_W_S2))       # Referencia Neyman

tabla_resumen_disenos <- tibble(
  Metodo              = c("MAS (Referencia)", "MAE Proporcional (Seleccionado)", "MAE Neyman (Referencia)"),
  n_total             = c(n_mas, n_total, n_ney),
  Ahorro_n_vs_MAS_pct = round(100 * (1 - n_total / n_mas), 1),
  Error_Absoluto_d    = round(d_imc, 4),
  Error_Relativo_pct  = er * 100
)

# Asignación proporcional exacta por estrato (ajuste por redondeo en estrato mayor)
n_exacto <- n_total * W_h
n_h      <- round(n_exacto)
n_h[which.max(N_h)] <- n_h[which.max(N_h)] + (n_total - sum(n_h))
stopifnot(sum(n_h) == n_total)

tabla_afijacion <- resumen_estratos %>%
  mutate(
    W_h       = round(W_h, 4),
    IMC_mean  = round(IMC_mean, 2),
    IMC_sd    = round(IMC_sd, 2),
    IMC_var   = round(IMC_var, 2),
    PABD_mean = round(PABD_mean, 2),
    PABD_sd   = round(PABD_sd, 2),
    EXC_pct   = round(EXC_pct, 1),
    OBES_pct  = round(OBES_pct, 1),
    n_exacto  = round(n_exacto, 2),
    n_h       = as.integer(n_h),
    f_h       = round(n_h / N_h, 4)
  )

# ==============================================================================
# FASE 4: SELECCIÓN MUESTRAL (S.STSI) Y ESTIMACIÓN DE PARÁMETROS (E.STSI)
# ==============================================================================
set.seed(20267)
sam     <- as.vector(S.STSI(marco_est$estrato_altitud, N_h, n_h))
muestra <- marco_est[sam, ]

vars_estudio <- tibble(
  Variable    = c("imc", "perimetro_abd_cm", "exceso_peso", "obesidad", "obes_abd_idf"),
  Descripcion = c(
    "Índice de masa corporal (kg/m²)",
    "Perímetro abdominal (cm)",
    "Exceso de peso (IMC >= 25)",
    "Obesidad (IMC >= 30)",
    "Obesidad abdominal (criterio IDF)"
  ),
  Tipo        = c("Media", "Media", "Proporcion", "Proporcion", "Proporcion")
)

estima <- muestra %>%
  select(all_of(vars_estudio$Variable)) %>%
  mutate(across(everything(), as.numeric)) %>%
  as.data.frame()

est_totales <- E.STSI(muestra$estrato_altitud, N_h, n_h, estima)

generar_tabla_estimaciones <- function(var_nombre, desc_var, tipo_var, objeto_est, marco_df, N_vec, Z_val) {
  mat          <- objeto_est[, , var_nombre]
  N_tot        <- sum(N_vec)
  H            <- length(N_vec)
  estratos_nom <- levels(marco_df$estrato_altitud)

  # A) Estimación por estrato (columnas 1..H) -> y_bar_h = t_hat_h / N_h
  t_hat_h <- as.numeric(mat[1, 1:H])
  se_t_h  <- as.numeric(mat[2, 1:H])
  cve_h   <- as.numeric(mat[3, 1:H])
  deff_h  <- as.numeric(mat[4, 1:H])

  est_h <- t_hat_h / N_vec
  ee_h  <- se_t_h / N_vec

  reales_h <- marco_df %>%
    group_by(estrato_altitud) %>%
    summarise(real = mean(.data[[var_nombre]]), .groups = "drop") %>%
    pull(real)

  df_estratos <- tibble(
    Diseno         = "MAE Proporcional Altitud (n=492)",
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
    Diseno         = "MAE Proporcional Altitud (n=492)",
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

# ANOVA unifactorial por altitud en la muestra extraída (n = 492)
anova_altitud_muestra <- calcular_anova_icc(muestra, "estrato_altitud", vars_anova)

# ==============================================================================
# FASE 5: ESTADÍSTICA DESCRIPTIVA Y GRÁFICOS DEPURADOS (BOXPLOTS Y BARRAS)
# ==============================================================================
tabla_desc_altitud <- muestra %>%
  group_by(estrato_altitud) %>%
  summarise(
    n_h            = n(),
    IMC_media      = round(mean(imc), 2),
    IMC_de         = round(sd(imc), 2),
    IMC_mediana    = round(median(imc), 2),
    PABD_media     = round(mean(perimetro_abd_cm), 2),
    PABD_de        = round(sd(perimetro_abd_cm), 2),
    PABD_mediana   = round(median(perimetro_abd_cm), 2),
    Exceso_pct     = round(100 * mean(exceso_peso), 1),
    Obesidad_pct   = round(100 * mean(obesidad), 1),
    Obes_Abd_pct   = round(100 * mean(obes_abd_idf), 1),
    .groups        = "drop"
  )

# Figura 1: Boxplot de IMC por Estrato de Altitud con umbrales OMS (25 y 30)
g1 <- ggplot(muestra, aes(x = estrato_altitud, y = imc, fill = estrato_altitud)) +
  geom_boxplot(alpha = 0.85, width = 0.55, outlier.size = 1.4, outlier.alpha = 0.75) +
  geom_hline(yintercept = 25, linetype = "dashed", color = "#D97706", linewidth = 0.8) +
  geom_hline(yintercept = 30, linetype = "dashed", color = "#B91C1C", linewidth = 0.8) +
  annotate("text", x = 3.48, y = 25.7, label = "Sobrepeso (25)", color = "#B45309",
           fontface = "bold", size = 3.1, hjust = 1) +
  annotate("text", x = 3.48, y = 30.8, label = "Obesidad (30)", color = "#B91C1C",
           fontface = "bold", size = 3.1, hjust = 1) +
  scale_fill_manual(values = colores_altitud) +
  labs(
    title    = "Índice de Masa Corporal (imc) por Estrato de Altitud Rural",
    subtitle = paste0("Muestra Estratificada Proporcional por Altitud (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Piso Altitudinal (msnm)",
    y        = "Índice de Masa Corporal (kg/m²)",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto() +
  theme(legend.position = "none")

ggsave("E2_Fig1_Boxplot_IMC_Altitud.png", g1, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 2: Boxplot de Perímetro Abdominal por Estrato de Altitud y Sexo
g2 <- ggplot(muestra, aes(x = estrato_altitud, y = perimetro_abd_cm, fill = sexo)) +
  geom_boxplot(alpha = 0.85, width = 0.65, outlier.size = 1.4, outlier.alpha = 0.75) +
  geom_hline(yintercept = 80, linetype = "dotted", color = "#BE123C", linewidth = 0.75) +
  geom_hline(yintercept = 94, linetype = "dashed", color = "#1D4ED8", linewidth = 0.75) +
  annotate("text", x = 0.55, y = 78.0, label = "Umbral IDF Mujer (80 cm)",
           color = "#BE123C", fontface = "bold", size = 3.0, hjust = 0) +
  annotate("text", x = 0.55, y = 96.0, label = "Umbral IDF Hombre (94 cm)",
           color = "#1D4ED8", fontface = "bold", size = 3.0, hjust = 0) +
  scale_fill_manual(values = colores_sexo) +
  labs(
    title    = "Perímetro Abdominal (perimetro_abd_cm) por Estrato de Altitud y Sexo",
    subtitle = paste0("Muestra Estratificada Proporcional por Altitud (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Piso Altitudinal (msnm)",
    y        = "Perímetro abdominal (cm)",
    fill     = "Sexo",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E2_Fig2_Boxplot_Perimetro_Altitud_Sexo.png", g2, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 3: Barras agrupadas de Prevalencia de Exceso de Peso y Obesidad por Altitud
datos_barras_alt <- tabla_desc_altitud %>%
  select(estrato_altitud, Exceso_pct, Obesidad_pct, Obes_Abd_pct) %>%
  pivot_longer(
    cols      = c(Exceso_pct, Obesidad_pct, Obes_Abd_pct),
    names_to  = "Indicador",
    values_to = "Prevalencia"
  ) %>%
  mutate(
    Indicador = recode(
      Indicador,
      "Exceso_pct"   = "Exceso de peso (IMC >= 25)",
      "Obesidad_pct" = "Obesidad (IMC >= 30)",
      "Obes_Abd_pct" = "Obesidad abdominal (IDF)"
    )
  )

g3 <- ggplot(datos_barras_alt, aes(x = estrato_altitud, y = Prevalencia, fill = Indicador)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.68, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f%%", Prevalencia)),
            position = position_dodge(width = 0.78), vjust = -0.45, size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c(
    "Exceso de peso (IMC >= 25)" = "#E05A47",
    "Obesidad (IMC >= 30)"       = "#457B9D",
    "Obesidad abdominal (IDF)"   = "#2A9D8F"
  )) +
  scale_y_continuous(limits = c(0, 85), breaks = seq(0, 80, 20)) +
  labs(
    title    = "Prevalencia de Exceso de Peso, Obesidad y Obesidad Abdominal por Altitud",
    subtitle = paste0("Muestra Estratificada Proporcional por Altitud (n = ", nrow(muestra), " adultos rurales, ENDES 2025)"),
    x        = "Piso Altitudinal (msnm)",
    y        = "Prevalencia (%)",
    fill     = "Indicador Antropométrico",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E2_Fig3_Barras_ExcesoPeso_Obesidad_Altitud.png", g3, width = 9, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# FASE 6: EXPORTACIÓN DE RESULTADOS A EXCEL EN LA CARPETA ACTUAL
# ==============================================================================
write_xlsx(
  list(
    "01_Resumen_Disenos"     = tabla_resumen_disenos,
    "02_Afijacion_Altitud"   = tabla_afijacion,
    "03_ANOVA_Marco_N"       = anova_altitud_marco,
    "04_Estimadores_Global"  = tabla_estimaciones_global,
    "05_Estimadores_Detalle" = tabla_estimaciones,
    "06_Descriptivo_Altitud" = tabla_desc_altitud,
    "07_ANOVA_Muestra_n492"  = anova_altitud_muestra,
    "08_Muestra_Altitud_492" = muestra
  ),
  path = "Resultados_02_MAE_IMC_Perimetro_Altitud.xlsx"
)

cat("\n=== ESTUDIO 02 (MAE ALTITUD: IMC Y PERÍMETRO ABDOMINAL) EJECUTADO CORRECTAMENTE ===\n")
print(tabla_resumen_disenos)
print(tabla_afijacion)
print(tabla_estimaciones_global %>% select(Variable, Param_Marco, Estimador, Error_Estandar, CV_pct, Precision_INEI, DEFF, Cubre_Param), width = Inf)
