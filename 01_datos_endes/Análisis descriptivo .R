# ==============================================================================
# FASE 0: RENOMBRAMIENTO Y DIAGNOSTICO PREVIO (SIN ELIMINAR OBSERVACIONES)
# Proyecto: Encuesta de Salud - Ambito Rural (ENDES 2025)
# ==============================================================================

library(tidyverse)
library(haven)
library(writexl)

# Rutas del proyecto (descomenta setwd si no usas .Rproj)
# setwd("C:/Users/rcard/OneDrive/Desktop/Muestreo/1038-Modulo1640/Proyecto final muestreo")

dir_crudos    <- "1.bases de datos"
dir_depurados <- "3.datos_depurados"
dir.create(dir_depurados, showWarnings = FALSE, recursive = TRUE)

# 1. Lectura de columnas seleccionadas (sin eliminar filas)
cols_cs01 <- c(
  "HHID", "QHCLUSTER", "QSRESULT", "Peso15_AMAS",
  "QSSEXO", "QS23", "QS24", "QS25N", "QS25AA", "QS26", "QS27",
  "QS100", "QS102", "QS104", "QS107", "QS109",
  "QS200", "QS206", "QS208",
  "QS900", "QS901", "QS902",
  "QS903S", "QS903D", "QS905S", "QS905D", "QS906",
  "QS907", "QS908"
)

cs01 <- read_csv(
  file.path(dir_crudos, "CSALUD01_2025.csv"),
  col_select = all_of(cols_cs01),
  col_types = cols(.default = col_character()),
  na = c("", " ", "NA"),
  show_col_types = FALSE
) %>%
  mutate(across(everything(), ~ na_if(str_trim(.x), "")))

rech0 <- read_dta(file.path(dir_crudos, "RECH0_2025.dta")) %>%
  transmute(
    HHID   = str_trim(as.character(HHID)),
    HV022  = as.numeric(HV022),
    HV024  = as.character(as_factor(HV024)),
    HV025  = as.numeric(HV025),
    HV040  = as.numeric(HV040),
    UBIGEO = str_trim(as.character(UBIGEO))
  )

# 2. Cruce por HHID, filtro rural (HV025 == 2) y RENOMBRAMIENTO
rural_renombrada <- cs01 %>%
  left_join(rech0, by = "HHID") %>%
  filter(HV025 == 2) %>%
  transmute(
    id_hogar                = HHID,
    conglomerado            = as.numeric(QHCLUSTER),
    estrato_endes           = HV022,
    departamento            = HV024,
    altitud_msnm            = HV040,
    ubigeo                  = UBIGEO,
    resultado_entrevista    = QSRESULT,
    factor_ponderacion      = as.numeric(Peso15_AMAS) / 1e6,
    sexo                    = QSSEXO,
    edad                    = as.numeric(QS23),
    asistio_escuela         = QS24,
    nivel_educativo         = QS25N,
    lengua_materna          = QS25AA,
    tiene_seguro            = QS26,
    institucion_seguro      = QS27,
    medicion_pa_12m         = QS100,
    diag_hta                = QS102,
    medicacion_hta_12m      = QS104,
    medicion_glucosa_12m    = QS107,
    diag_diabetes           = QS109,
    fumo_12m                = QS200,
    alcohol_alguna_vez      = QS206,
    alcohol_12m             = QS208,
    peso_kg                 = as.numeric(QS900),
    talla_cm                = as.numeric(QS901),
    resultado_antropometria = QS902,
    pas_1                   = as.numeric(QS903S),
    pad_1                   = as.numeric(QS903D),
    pas_2                   = as.numeric(QS905S),
    pad_2                   = as.numeric(QS905D),
    resultado_pa            = QS906,
    perimetro_abd_cm        = as.numeric(QS907),
    resultado_perim_abd     = QS908
  )

# 3. Verificacion de duplicados (filas e IDs)
resumen_duplicados <- tibble(
  Verificacion = c(
    "Total registros rurales (HV025 = 2)",
    "Filas completamente duplicadas",
    "Registros duplicados en id_hogar (HHID)"
  ),
  Cantidad = c(
    nrow(rural_renombrada),
    sum(duplicated(rural_renombrada)),
    sum(duplicated(rural_renombrada$id_hogar))
  )
)

# 4. Auditoria de NA's por variable (vacios + codigos especiales del diccionario)
vars_cod8   <- c("medicion_pa_12m", "diag_hta", "medicacion_hta_12m",
                 "medicion_glucosa_12m", "diag_diabetes", "fumo_12m",
                 "alcohol_alguna_vez", "alcohol_12m")
vars_cod900 <- c("peso_kg", "talla_cm", "pas_1", "pad_1", "pas_2", "pad_2", "perimetro_abd_cm")

auditoria_na <- map_dfr(names(rural_renombrada), function(v) {
  x <- rural_renombrada[[v]]
  n_vacio <- sum(is.na(x))
  n_esp   <- case_when(
    v %in% vars_cod8   ~ sum(x == "8", na.rm = TRUE),
    v %in% vars_cod900 ~ sum(x >= 900, na.rm = TRUE),
    TRUE ~ 0L
  )
  n_tot <- n_vacio + n_esp
  tibble(
    Variable        = v,
    NA_vacio        = n_vacio,
    Cod_especial_NA = n_esp,
    NA_total        = n_tot,
    Pct_NA          = round(100 * n_tot / nrow(rural_renombrada), 2),
    Valores_unicos  = n_distinct(x, na.rm = TRUE)
  )
})

# 5. Recodificar codigos >= 900 a NA (sin eliminar filas) y crear derivadas
rural_cuant <- rural_renombrada %>%
  mutate(
    across(all_of(vars_cod900), ~ if_else(.x >= 900, NA_real_, .x)),
    imc      = peso_kg / ((talla_cm / 100)^2),
    pas_prom = (pas_1 + pas_2) / 2,
    pad_prom = (pad_1 + pad_2) / 2
  )

vars_resumen <- c(
  "altitud_msnm", "edad", "peso_kg", "talla_cm", "imc",
  "pas_1", "pas_2", "pas_prom", "pad_1", "pad_2", "pad_prom",
  "perimetro_abd_cm", "factor_ponderacion"
)

# 6. Medidas de resumen y rangos de deteccion de atipicos (Tukey 1.5 * IQR)
resumen_cuantitativas <- map_dfr(vars_resumen, function(v) {
  x   <- rural_cuant[[v]]
  q1  <- as.numeric(quantile(x, 0.25, na.rm = TRUE))
  med <- as.numeric(quantile(x, 0.50, na.rm = TRUE))
  q3  <- as.numeric(quantile(x, 0.75, na.rm = TRUE))
  iqr <- q3 - q1
  li  <- q1 - 1.5 * iqr
  ls  <- q3 + 1.5 * iqr
  tibble(
    Variable       = v,
    N_valido       = sum(!is.na(x)),
    N_NA           = sum(is.na(x)),
    Media          = round(mean(x, na.rm = TRUE), 2),
    DE             = round(sd(x, na.rm = TRUE), 2),
    Min            = round(min(x, na.rm = TRUE), 2),
    Q1             = round(q1, 2),
    Mediana        = round(med, 2),
    Q3             = round(q3, 2),
    Max            = round(max(x, na.rm = TRUE), 2),
    IQR            = round(iqr, 2),
    Lim_Inf_Tukey  = round(li, 2),
    Lim_Sup_Tukey  = round(ls, 2),
    Atipicos_Inf   = sum(x < li, na.rm = TRUE),
    Atipicos_Sup   = sum(x > ls, na.rm = TRUE),
    Atipicos_Total = sum(x < li | x > ls, na.rm = TRUE)
  )
})

# 7. Exportar reporte de diagnostico previo a Excel
write_xlsx(
  list(
    "01_Duplicados"        = resumen_duplicados,
    "02_Auditoria_NA"      = auditoria_na,
    "03_Resumen_Atipicos"  = resumen_cuantitativas
  ),
  path = file.path(dir_depurados, "01_diagnostico_previo_rural.xlsx")
)

print(resumen_duplicados)
print(auditoria_na, n = 35)
print(resumen_cuantitativas, width = Inf)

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
