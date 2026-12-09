# ==============================================================================
# UNIVERSIDAD NACIONAL AGRARIA LA MOLINA - ESTADÍSTICA E INFORMÁTICA
# Curso: Estrategias de Muestreo (Ciclo 2026-2)
# Estudio 01: Evaluación del Riesgo Cardiovascular Rural (ENDES 2025)
# Responsable: Ricardo Gabriel Cárdenas Panduro
# Diseño: Muestreo Aleatorio Estratificado sin Reemplazo (MAE / STSI)
# Estratos (H = 9): Región Natural Rural x Grupo Etario
# Afijación seleccionada: Óptima de Neyman (n = 421; variable guía: pas_prom)
# ==============================================================================

# Instalar paquetes si faltan (ejecutar una sola vez):
# install.packages(c("tidyverse", "readxl", "writexl"))

library(tidyverse)
library(readxl)
library(writexl)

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

# Clasificación territorial rural homogénea del equipo (24 departamentos -> 3 regiones)
deptos_costa  <- c("Tumbes", "Piura", "Lambayeque", "La Libertad",
                   "Lima", "Ica", "Moquegua", "Tacna")
deptos_sierra <- c("Cajamarca", "Ancash", "Áncash", "Huanuco", "Huánuco", "Pasco",
                   "Junin", "Junín", "Huancavelica", "Ayacucho", "Apurimac",
                   "Apurímac", "Cusco", "Puno", "Arequipa")
deptos_selva  <- c("Amazonas", "Loreto", "San Martin", "San Martín",
                   "Ucayali", "Madre de Dios")

# Escala oficial de precisión relativa INEI según Coeficiente de Variación (CV %)
clasificar_precision_inei <- function(cv_pct) {
  case_when(
    is.na(cv_pct) | is.infinite(cv_pct) ~ "No calculable",
    cv_pct < 5                          ~ "Muy buena",
    cv_pct < 10                         ~ "Buena",
    cv_pct < 15                         ~ "Aceptable",
    TRUE                                ~ "Referencial"
  )
}

# Función homogénea de ANOVA unifactorial + Eta^2 + ICC (fórmula de Kish / Cochran)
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

# Paleta y tema gráfico homogeneizado para todos los gráficos del informe
colores_region <- c("Costa" = "#E05A47", "Sierra" = "#457B9D", "Selva" = "#2A9D8F")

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
# FASE 1: CARGA DEL MARCO DEPURADO Y CONSTRUCCIÓN DE LOS 9 ESTRATOS
# ==============================================================================
tabla1_filtros <- read_excel(archivo_insumo, sheet = "01_Embudo_Filtros")
marco_raw      <- read_excel(archivo_insumo, sheet = hoja_marco)

marco_diseno <- marco_raw %>%
  mutate(
    id_hogar       = as.character(id_hogar),
    departamento   = str_trim(as.character(departamento)),
    sexo           = str_trim(as.character(sexo)),
    grupo_edad     = str_trim(as.character(grupo_edad)),
    region_natural = case_when(
      departamento %in% deptos_costa  ~ "Costa",
      departamento %in% deptos_sierra ~ "Sierra",
      departamento %in% deptos_selva  ~ "Selva",
      TRUE                            ~ NA_character_
    ),
    estrato = paste(region_natural, "|", grupo_edad),
    # Indicador clínico complementario: obesidad abdominal (criterio IDF/OMS)
    obes_abd_idf = as.integer(
      (sexo == "Hombre" & perimetro_abd_cm >= 94) |
      (sexo == "Mujer"  & perimetro_abd_cm >= 80)
    ),
    # Costo unitario operativo rural (S/ por persona entrevistada y medida)
    costo_unitario = case_when(
      region_natural == "Costa"  ~ 35,
      region_natural == "Sierra" ~ 55,
      region_natural == "Selva"  ~ 80
    )
  ) %>%
  arrange(estrato, id_hogar) # Orden determinístico para reproducibilidad exacta

stopifnot(
  nrow(marco_diseno) == 10939,
  sum(is.na(marco_diseno$region_natural)) == 0,
  sum(is.na(marco_diseno$pas_prom)) == 0,
  sum(is.na(marco_diseno$perimetro_abd_cm)) == 0,
  sum(is.na(marco_diseno$exceso_peso)) == 0
)

# ==============================================================================
# FASE 2: VALIDACIÓN DEL DISEÑO — ANOVA E ICC (rho) EN EL MARCO RURAL
# ==============================================================================
vars_anova <- c("pas_prom", "perimetro_abd_cm", "exceso_peso",
                "imc", "pad_prom", "hta_medida")

anova_estratos_marco      <- calcular_anova_icc(marco_diseno, "estrato", vars_anova)
anova_conglomerados_marco <- calcular_anova_icc(marco_diseno, "conglomerado", vars_anova)

anova_bifactorial_marco <- map_dfr(c("pas_prom", "perimetro_abd_cm", "exceso_peso"), function(v) {
  mod <- aov(as.formula(paste(v, "~ region_natural * grupo_edad")), data = marco_diseno)
  tab <- summary(mod)[[1]]
  tibble(
    Variable = v,
    Fuente   = str_trim(rownames(tab)),
    gl       = tab[, "Df"],
    SC       = round(tab[, "Sum Sq"], 2),
    CM       = round(tab[, "Mean Sq"], 2),
    F_estad  = round(tab[, "F value"], 2),
    p_valor  = signif(tab[, "Pr(>F)"], 3)
  )
})

# ==============================================================================
# FASE 3: TAMAÑO DE MUESTRA Y ASIGNACIÓN (MAS, PROP, NEYMAN, ÓPTIMA COSTOS)
# ==============================================================================
N_total <- nrow(marco_diseno)
Z_95    <- 1.96
E_pas   <- 1.5
V0      <- (E_pas / Z_95)^2

tabla_estratos <- marco_diseno %>%
  group_by(estrato, region_natural, grupo_edad) %>%
  summarise(
    N_h      = n(),
    c_h      = first(costo_unitario),
    PAS_mean = mean(pas_prom),
    S_h_pas  = sd(pas_prom),
    .groups  = "drop"
  ) %>%
  mutate(W_h = N_h / N_total) %>%
  arrange(estrato)

S2_pas_pop <- var(marco_diseno$pas_prom)
den_comun  <- (N_total^2) * V0 + sum(tabla_estratos$N_h * (tabla_estratos$S_h_pas^2))

n_mas  <- ceiling((N_total * Z_95^2 * S2_pas_pop) / ((N_total - 1) * E_pas^2 + Z_95^2 * S2_pas_pop))
n_prop <- ceiling((N_total * sum(tabla_estratos$N_h * (tabla_estratos$S_h_pas^2))) / den_comun)
n_ney  <- ceiling((sum(tabla_estratos$N_h * tabla_estratos$S_h_pas)^2) / den_comun)
n_opt  <- ceiling(
  (sum(tabla_estratos$N_h * tabla_estratos$S_h_pas * sqrt(tabla_estratos$c_h)) *
   sum(tabla_estratos$N_h * tabla_estratos$S_h_pas / sqrt(tabla_estratos$c_h))) / den_comun
)

redondear_asignacion <- function(pesos, n_objetivo) {
  raw   <- pesos * n_objetivo
  ent   <- floor(raw)
  falta <- n_objetivo - sum(ent)
  if (falta > 0) {
    idx <- order(raw - ent, decreasing = TRUE)[seq_len(falta)]
    ent[idx] <- ent[idx] + 1L
  }
  as.integer(ent)
}

w_prop <- tabla_estratos$W_h
w_ney  <- (tabla_estratos$N_h * tabla_estratos$S_h_pas) / sum(tabla_estratos$N_h * tabla_estratos$S_h_pas)
w_opt  <- (tabla_estratos$N_h * tabla_estratos$S_h_pas / sqrt(tabla_estratos$c_h)) /
          sum(tabla_estratos$N_h * tabla_estratos$S_h_pas / sqrt(tabla_estratos$c_h))

tabla_asignacion <- tabla_estratos %>%
  mutate(
    n_h_Prop   = redondear_asignacion(w_prop, n_prop),
    n_h_Neyman = redondear_asignacion(w_ney,  n_ney),
    n_h_Optima = redondear_asignacion(w_opt,  n_opt),
    f_h_Neyman = round(n_h_Neyman / N_h, 4)
  )

costo_medio_pop <- sum(tabla_asignacion$W_h * tabla_asignacion$c_h)
tabla_resumen_disenos <- tibble(
  Metodo  = c("MAS (Referencia)", "MAE Proporcional", "MAE Neyman (Seleccionado)", "MAE Óptima con Costos"),
  n_total = c(n_mas, n_prop, n_ney, n_opt),
  Ahorro_n_vs_MAS_pct = round(100 * (1 - n_total / n_mas), 1),
  Costo_Total_Soles   = round(c(
    n_mas * costo_medio_pop,
    sum(tabla_asignacion$n_h_Prop   * tabla_asignacion$c_h),
    sum(tabla_asignacion$n_h_Neyman * tabla_asignacion$c_h),
    sum(tabla_asignacion$n_h_Optima * tabla_asignacion$c_h)
  ), 2)
) %>%
  mutate(Ahorro_Costo_vs_MAS_pct = round(100 * (1 - Costo_Total_Soles / Costo_Total_Soles[1]), 1))

# ==============================================================================
# FASE 4: SELECCIÓN MUESTRAL Y ESTIMACIÓN — AFIJACIÓN DE NEYMAN (n = 421)
# ==============================================================================
extraer_muestra_mae <- function(df_marco, df_asig, col_nh, semilla = 2025) {
  set.seed(semilla)
  map_dfr(seq_len(nrow(df_asig)), function(i) {
    est_i <- df_asig$estrato[i]
    nh_i  <- df_asig[[col_nh]][i]
    df_marco %>%
      filter(estrato == est_i) %>%
      slice_sample(n = nh_i, replace = FALSE)
  })
}

muestra_neyman <- extraer_muestra_mae(marco_diseno, tabla_asignacion, "n_h_Neyman", semilla = 2025)

vars_estimar <- tibble(
  Variable = c("pas_prom", "perimetro_abd_cm", "imc", "pad_prom",
               "exceso_peso", "obes_abd_idf", "hta_medida", "hta_diag",
               "medicion_pa_12m", "tiene_seguro"),
  Descripcion = c(
    "Presión arterial sistólica promedio (mmHg)",
    "Perímetro abdominal (cm)",
    "Índice de masa corporal (kg/m²)",
    "Presión arterial diastólica promedio (mmHg)",
    "Exceso de peso (IMC >= 25)",
    "Obesidad abdominal (criterio IDF)",
    "Hipertensión arterial medida (>=140/90)",
    "Hipertensión arterial diagnosticada",
    "Medición de presión arterial últimos 12m",
    "Afiliación a seguro de salud"
  ),
  Tipo = c(rep("Media", 4), rep("Proporcion", 6))
)

tabla_est_neyman <- map_dfr(seq_len(nrow(vars_estimar)), function(k) {
  v     <- vars_estimar$Variable[k]
  desc  <- vars_estimar$Descripcion[k]
  vtipo <- vars_estimar$Tipo[k]
  n_tot <- nrow(muestra_neyman)

  por_h <- tabla_asignacion %>%
    select(estrato, N_h, W_h) %>%
    rowwise() %>%
    mutate(
      vals     = list(na.omit(muestra_neyman[[v]][muestra_neyman$estrato == estrato])),
      n_h      = length(vals),
      y_h      = mean(vals),
      s2_h     = var(vals),
      var_comp = (W_h^2) * (1 - n_h / N_h) * (s2_h / n_h)
    ) %>%
    ungroup()

  est_st      <- sum(por_h$W_h * por_h$y_h)
  var_st      <- sum(por_h$var_comp)
  ee_st       <- sqrt(var_st)
  cv_pct      <- 100 * ee_st / est_st
  ic_inf      <- est_st - Z_95 * ee_st
  ic_sup      <- est_st + Z_95 * ee_st
  s2_muestra  <- var(muestra_neyman[[v]], na.rm = TRUE)
  var_mas     <- (1 - n_tot / N_total) * (s2_muestra / n_tot)
  deff        <- var_st / var_mas
  param_marco <- mean(marco_diseno[[v]], na.rm = TRUE)

  tibble(
    Diseno         = "MAE Neyman (n=421)",
    Variable       = v,
    Descripcion    = desc,
    Tipo           = vtipo,
    Param_Marco    = round(param_marco, 4),
    Estimador      = round(est_st, 4),
    Varianza_est   = round(var_st, 6),
    Error_Estandar = round(ee_st, 4),
    CV_pct         = round(cv_pct, 2),
    Precision_INEI = clasificar_precision_inei(cv_pct),
    IC95_Inf       = round(ic_inf, 4),
    IC95_Sup       = round(ic_sup, 4),
    DEFF           = round(deff, 2),
    Cubre_Param    = if_else(ic_inf <= param_marco & param_marco <= ic_sup, "Si", "No")
  )
})

# Indicador de brecha de subdiagnóstico de HTA en la muestra Neyman
subdiag_muestra <- muestra_neyman %>%
  filter(hta_medida == 1L) %>%
  summarise(
    Casos_HTA_Medida    = n(),
    Sin_Diagnostico     = sum(hta_diag == 0L),
    Pct_Subdiag_Muestra = round(100 * mean(hta_diag == 0L), 2),
    Pct_Subdiag_Marco   = round(100 * mean(marco_diseno$subdiag_hta, na.rm = TRUE), 2)
  )

# ANOVA unifactorial por estrato e ICC en la muestra extraída (n = 421)
anova_estratos_muestra <- calcular_anova_icc(muestra_neyman, "estrato", vars_anova)

# ==============================================================================
# FASE 5: ESTADÍSTICA DESCRIPTIVA Y GRÁFICOS DEPURADOS (BOXPLOTS Y BARRAS)
# ==============================================================================
tabla_resumen_estrato <- muestra_neyman %>%
  mutate(
    region_natural = factor(region_natural, levels = c("Costa", "Sierra", "Selva")),
    grupo_edad     = factor(grupo_edad, levels = c("15-29", "30-59", "60+"))
  ) %>%
  group_by(region_natural, grupo_edad, estrato) %>%
  summarise(
    n_h          = n(),
    PAS_media    = round(mean(pas_prom), 2),
    PAS_de       = round(sd(pas_prom), 2),
    PAS_mediana  = round(median(pas_prom), 2),
    PERIM_media  = round(mean(perimetro_abd_cm), 2),
    PERIM_de     = round(sd(perimetro_abd_cm), 2),
    PERIM_med    = round(median(perimetro_abd_cm), 2),
    IMC_media    = round(mean(imc), 2),
    Exceso_pct   = round(100 * mean(exceso_peso), 1),
    HTA_med_pct  = round(100 * mean(hta_medida), 1),
    Tamizaje_pct = round(100 * mean(medicion_pa_12m, na.rm = TRUE), 1),
    .groups      = "drop"
  )

muestra_plot <- muestra_neyman %>%
  mutate(
    region_natural = factor(region_natural, levels = c("Costa", "Sierra", "Selva")),
    grupo_edad     = factor(grupo_edad, levels = c("15-29", "30-59", "60+"))
  )

# Figura 1: Boxplot de Presión Arterial Sistólica por Región Natural y Grupo Etario
g1 <- ggplot(muestra_plot, aes(x = grupo_edad, y = pas_prom, fill = region_natural)) +
  geom_boxplot(alpha = 0.85, width = 0.68, outlier.size = 1.4, outlier.alpha = 0.75) +
  geom_hline(yintercept = 140, linetype = "dashed", color = "#B91C1C", linewidth = 0.8) +
  annotate("text", x = 0.62, y = 143.5, label = "Umbral HTA (140 mmHg)",
           color = "#B91C1C", fontface = "bold", size = 3.2, hjust = 0) +
  scale_fill_manual(values = colores_region) +
  labs(
    title    = "Presión Arterial Sistólica (pas_prom) por Región Natural Rural y Grupo Etario",
    subtitle = "Muestra Estratificada con Afijación de Neyman (n = 421 adultos rurales, ENDES 2025)",
    x        = "Grupo Etario (años)",
    y        = "Presión arterial sistólica promedio (mmHg)",
    fill     = "Región Natural",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E1_Fig1_Boxplot_PAS_Region_Edad.png", g1, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 2: Boxplot de Perímetro Abdominal por Región Natural y Grupo Etario
g2 <- ggplot(muestra_plot, aes(x = grupo_edad, y = perimetro_abd_cm, fill = region_natural)) +
  geom_boxplot(alpha = 0.85, width = 0.68, outlier.size = 1.4, outlier.alpha = 0.75) +
  scale_fill_manual(values = colores_region) +
  labs(
    title    = "Perímetro Abdominal (perimetro_abd_cm) por Región Natural Rural y Grupo Etario",
    subtitle = "Muestra Estratificada con Afijación de Neyman (n = 421 adultos rurales, ENDES 2025)",
    x        = "Grupo Etario (años)",
    y        = "Perímetro abdominal (cm)",
    fill     = "Región Natural",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E1_Fig2_Boxplot_Perimetro_Region_Edad.png", g2, width = 9, height = 5, dpi = 300, bg = "white")

# Figura 3: Barras agrupadas de Prevalencia de Exceso de Peso por Región y Edad
g3 <- ggplot(tabla_resumen_estrato, aes(x = grupo_edad, y = Exceso_pct, fill = region_natural)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.68, color = "#1E293B", linewidth = 0.25) +
  geom_text(aes(label = sprintf("%.1f%%", Exceso_pct)),
            position = position_dodge(width = 0.78), vjust = -0.45, size = 3.2, fontface = "bold") +
  scale_fill_manual(values = colores_region) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20)) +
  labs(
    title    = "Prevalencia de Exceso de Peso (exceso_peso, IMC >= 25) por Región y Edad",
    subtitle = "Muestra Estratificada con Afijación de Neyman (n = 421 adultos rurales, ENDES 2025)",
    x        = "Grupo Etario (años)",
    y        = "Prevalencia (%)",
    fill     = "Región Natural",
    caption  = "Fuente: Elaboración propia a partir de ENDES 2025 (INEI)."
  ) +
  tema_proyecto()

ggsave("E1_Fig3_Barras_ExcesoPeso_Region_Edad.png", g3, width = 9, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# FASE 6: EXPORTACIÓN DE RESULTADOS A EXCEL EN LA CARPETA ACTUAL
# ==============================================================================
write_xlsx(
  list(
    "01_Embudo_Filtros"      = tabla1_filtros,
    "02_ANOVA_Estratos_N"    = anova_estratos_marco,
    "03_ANOVA_Bifactorial_N" = anova_bifactorial_marco,
    "04_ANOVA_Conglom_N"     = anova_conglomerados_marco,
    "05_Resumen_Disenos"     = tabla_resumen_disenos,
    "06_Asignacion_Estratos" = tabla_asignacion %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
    "07_Estimadores_Neyman"  = tabla_est_neyman,
    "08_Subdiagnostico_HTA"  = subdiag_muestra,
    "09_Descriptivo_Estrato" = tabla_resumen_estrato,
    "10_ANOVA_Muestra_n421"  = anova_estratos_muestra,
    "11_Muestra_Neyman_421"  = muestra_neyman
  ),
  path = "Resultados_01_MAE_Cardiovascular.xlsx"
)

cat("\n=== ESTUDIO 01 (MAE CARDIOVASCULAR) EJECUTADO CORRECTAMENTE ===\n")
print(tabla_resumen_disenos)
print(tabla_est_neyman %>% select(Variable, Param_Marco, Estimador, Error_Estandar, CV_pct, Precision_INEI, DEFF, Cubre_Param), width = Inf)
print(subdiag_muestra)
