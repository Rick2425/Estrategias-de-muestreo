# ==============================================================================
# FASE 1: FILTRACION SECUENCIAL JUSTIFICADA Y CONSTRUCCION DEL MARCO RURAL
# Requiere haber ejecutado la Fase 0 (objeto: rural_renombrada, cs01, rech0)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. APLICACION SECUENCIAL DE FILTROS (CON CONTEO EXACTO EN CADA PASO)
# ------------------------------------------------------------------------------
# Paso 0: Base nacional integrada (referencia inicial del embudo)
n_p0 <- nrow(cs01)
c_p0 <- n_distinct(cs01$QHCLUSTER)

# F1: Ambito rural (ya aplicado en rural_renombrada: HV025 == 2)
df_f1 <- rural_renombrada
n_p1  <- nrow(df_f1); c_p1 <- n_distinct(df_f1$conglomerado)

# F2: Entrevista de salud completa (QSRESULT == "1")
df_f2 <- df_f1 %>% filter(resultado_entrevista == "1")
n_p2  <- nrow(df_f2); c_p2 <- n_distinct(df_f2$conglomerado)

# F3: Antropometria valida (QS902 en {1, 4} y sin codigos especiales >= 900)
df_f3 <- df_f2 %>%
  filter(
    resultado_antropometria %in% c("1", "4"),
    !is.na(peso_kg),  peso_kg  < 500,
    !is.na(talla_cm), talla_cm < 300
  )
n_p3 <- nrow(df_f3); c_p3 <- n_distinct(df_f3$conglomerado)

# F4: Presion arterial valida (QS906 == "1" y ambas tomas < 400)
df_f4 <- df_f3 %>%
  filter(
    resultado_pa == "1",
    !is.na(pas_1), pas_1 < 400, !is.na(pas_2), pas_2 < 400,
    !is.na(pad_1), pad_1 < 400, !is.na(pad_2), pad_2 < 400
  )
n_p4 <- nrow(df_f4); c_p4 <- n_distinct(df_f4$conglomerado)

# F5: Perimetro abdominal valido (QS908 == "1" y QS907 < 400)
df_f5 <- df_f4 %>%
  filter(
    resultado_perim_abd == "1",
    !is.na(perimetro_abd_cm), perimetro_abd_cm < 400
  )
n_p5 <- nrow(df_f5); c_p5 <- n_distinct(df_f5$conglomerado)

# F6: Autorreporte de diagnostico de HTA valido (QS102 en {1, 2}; excluye 8 NS/NR)
df_f6 <- df_f5 %>%
  filter(diag_hta %in% c("1", "2"))
n_p6 <- nrow(df_f6); c_p6 <- n_distinct(df_f6$conglomerado)

# F7: Consistencia fisiologica, variables de estrato, factor de diseno y unicidad
df_f7 <- df_f6 %>%
  mutate(
    pas_prom = (pas_1 + pas_2) / 2,
    pad_prom = (pad_1 + pad_2) / 2,
    imc      = round(peso_kg / ((talla_cm / 100)^2), 2)
  ) %>%
  filter(
    pas_prom > pad_prom,
    sexo %in% c("1", "2"),
    !is.na(edad),
    !is.na(factor_ponderacion)
  )
stopifnot(sum(duplicated(df_f7$id_hogar)) == 0)
n_p7 <- nrow(df_f7); c_p7 <- n_distinct(df_f7$conglomerado)

# ------------------------------------------------------------------------------
# 2. RECODIFICACION FINAL, SALTOS ESTRUCTURALES Y VARIABLES DERIVADAS DEL MARCO
# ------------------------------------------------------------------------------
marco_rural_depurado <- df_f7 %>%
  mutate(
    # Variables de estratificacion (Sexo x Grupo Etario = 6 estratos)
    sexo = case_when(sexo == "1" ~ "Hombre", sexo == "2" ~ "Mujer"),
    grupo_edad = case_when(
      edad >= 15 & edad <= 29 ~ "15-29",
      edad >= 30 & edad <= 59 ~ "30-59",
      edad >= 60              ~ "60+"
    ),
    sexo_edad = paste(sexo, grupo_edad),
    
    # Correccion de saltos estructurales (sin eliminar filas)
    nivel_educativo = case_when(
      asistio_escuela == "2"          ~ "Sin nivel / No asistio",
      nivel_educativo == "0"          ~ "Inicial / Preescolar",
      nivel_educativo == "1"          ~ "Primaria",
      nivel_educativo == "2"          ~ "Secundaria",
      nivel_educativo == "3"          ~ "Superior No Universitaria",
      nivel_educativo %in% c("4","5") ~ "Superior Universitaria / Postgrado",
      TRUE ~ NA_character_
    ),
    lengua_materna = case_when(
      lengua_materna == "10"                ~ "Castellano",
      lengua_materna %in% as.character(1:9) ~ "Lengua originaria",
      lengua_materna %in% c("11", "12")     ~ "Lengua extranjera",
      TRUE ~ NA_character_
    ),
    tiene_seguro = if_else(tiene_seguro == "1", 1L, 0L),
    seguro_sis   = case_when(
      tiene_seguro == 0L ~ 0L,
      str_detect(coalesce(institucion_seguro, ""), "A") ~ 1L,
      TRUE ~ 0L
    ),
    
    # Indicadores cardiometabolicos clave (0 = No, 1 = Si)
    exceso_peso = as.integer(imc >= 25),
    obesidad    = as.integer(imc >= 30),
    hta_medida  = as.integer(pas_prom >= 140 | pad_prom >= 90),
    hta_diag    = if_else(diag_hta == "1", 1L, 0L),
    subdiag_hta = case_when(
      hta_medida == 1L & hta_diag == 0L ~ 1L,
      hta_medida == 1L & hta_diag == 1L ~ 0L,
      TRUE ~ NA_integer_
    ),
    
    # Variables secundarias (codigo 8 NS/NR -> NA sin eliminar observaciones)
    medicion_pa_12m      = case_when(medicion_pa_12m == "1" ~ 1L, medicion_pa_12m == "2" ~ 0L, TRUE ~ NA_integer_),
    medicion_glucosa_12m = case_when(medicion_glucosa_12m == "1" ~ 1L, medicion_glucosa_12m == "2" ~ 0L, TRUE ~ NA_integer_),
    diag_diabetes        = case_when(diag_diabetes == "1" ~ 1L, diag_diabetes == "2" ~ 0L, TRUE ~ NA_integer_),
    fumo_12m             = case_when(fumo_12m == "1" ~ 1L, fumo_12m == "2" ~ 0L, TRUE ~ NA_integer_),
    alcohol_12m          = case_when(
      alcohol_alguna_vez == "2" ~ 0L,
      alcohol_12m == "1"        ~ 1L,
      alcohol_12m == "2"        ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  select(
    id_hogar, conglomerado, estrato_endes, departamento, altitud_msnm, factor_ponderacion,
    sexo, edad, grupo_edad, sexo_edad,
    nivel_educativo, lengua_materna, tiene_seguro, seguro_sis,
    peso_kg, talla_cm, imc, pas_prom, pad_prom, perimetro_abd_cm,
    exceso_peso, obesidad, hta_medida, hta_diag, subdiag_hta,
    medicion_pa_12m, medicion_glucosa_12m, diag_diabetes, fumo_12m, alcohol_12m
  )

# ------------------------------------------------------------------------------
# 3. TABLA DOCUMENTADA DEL EMBUDO DE FILTRACION (LISTA PARA CAP. III)
# ------------------------------------------------------------------------------
tabla_filtros <- tibble(
  Filtro = c(
    "0. Base nacional integrada (CSALUD01 + RECH0)",
    "F1. Ambito rural (HV025 = 2)",
    "F2. Entrevista completa (QSRESULT = 1)",
    "F3. Antropometria valida (QS902 en {1,4}, sin 999.9)",
    "F4. Presion arterial valida (QS906 = 1, tomas < 400)",
    "F5. Perimetro abdominal valido (QS908 = 1, sin 999.9)",
    "F6. Autorreporte HTA valido (QS102 en {1,2}, sin cod. 8)",
    "F7. Consistencia clinica y diseno (PAS>PAD, sin NA en estrato/peso)"
  ),
  Retenidos     = c(n_p0, n_p1, n_p2, n_p3, n_p4, n_p5, n_p6, n_p7),
  Excluidos     = c(0, n_p0 - n_p1, n_p1 - n_p2, n_p2 - n_p3, n_p3 - n_p4, n_p4 - n_p5, n_p5 - n_p6, n_p6 - n_p7),
  Pct_Excluido  = round(100 * Excluidos / lag(Retenidos, default = n_p0), 2),
  Conglomerados = c(c_p0, c_p1, c_p2, c_p3, c_p4, c_p5, c_p6, c_p7),
  Justificacion = c(
    "Emparejamiento 1:1 por HHID sin registros perdidos",
    "Dominio geografico asignado al estudio (solo area rural)",
    "Elimina ausentes, rechazos, incompletas y discapacidad sin datos",
    "Garantiza IMC valido; conserva evaluadas en C. Hogar (cod. 4)",
    "Asegura dos tomas validas para la variable guia PAS",
    "Excluye rechazos y no elegibles (cod. 6) para cinta abdominal",
    "Excluye NS/NR para medir con exactitud la brecha de subdiagnostico",
    "Verifica plausibilidad fisiologica y completitud de estratos/pesos"
  )
)

tabla_estratos_marco <- marco_rural_depurado %>%
  group_by(sexo_edad) %>%
  summarise(
    N_h      = n(),
    W_h      = round(n() / nrow(marco_rural_depurado), 4),
    PAS_mean = round(mean(pas_prom), 2),
    PAS_sd   = round(sd(pas_prom), 2),
    IMC_mean = round(mean(imc), 2),
    IMC_sd   = round(sd(imc), 2),
    .groups  = "drop"
  )

# ------------------------------------------------------------------------------
# 4. EXPORTACION DEL MARCO DEPURADO FINAL
# ------------------------------------------------------------------------------
write_xlsx(
  list(
    "01_Embudo_Filtros"  = tabla_filtros,
    "02_Estratos_Marco"  = tabla_estratos_marco,
    "03_Marco_Rural_Dep" = marco_rural_depurado
  ),
  path = file.path(dir_depurados, "02_marco_rural_depurado_2025.xlsx")
)

saveRDS(marco_rural_depurado, file.path(dir_depurados, "marco_rural_depurado_2025.rds"))
write_csv(marco_rural_depurado, file.path(dir_depurados, "marco_rural_depurado_2025.csv"))

print(tabla_filtros, width = Inf)
print(tabla_estratos_marco)