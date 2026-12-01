if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

# Instalar paquete DIGCLASS para procesar esquema de clases EGP
# pak::pak("cimentadaj/DIGCLASS") 

pacman::p_load(
  dplyr, tidyr, ggplot2, sjmisc, sjPlot, corrplot, psych, kableExtra, 
  DIGCLASS, stargazer, ggthemes, showtext, broom, rempsyc
)

load(url("https://dataverse.harvard.edu/api/access/datafile/10797987"))

# ---- Selección de variables ----
datos <- elsoc_long_2016_2023 |>
  dplyr::transmute(
    idencuesta, ola,
    sexo = m0_sexo,
    edad = m0_edad,
    educ = m01,
    act_princ = m02,
    ocup = ciuo08_m03,
    relac_emp = m07,
    n_emp = m05,
    contrato = m10,
    horas_t = m12,
    educ_padre = m27,
    educ_madre = m28,
    nacionalidad = m45,
    nacionalidad_otro = m45_otro,
    comuna_nac = m47_comuna,
    pais_nac = m47_pais,
    indigena = m53,
    indigena_otro = m53_otro,
    red_apoyo_t = m55,
    red_principal_apoyo_t = m56,
    asist_teatro = s25_01,
    asist_concierto = s25_02,
    asist_cine = s25_03,
    asist_museos = s25_04,
    recibir_libros = s29,
    ocup_padre_otro = ciuo08_m22,
    ocup_padre = m57,

    relac_emp_padre = m58,
    padre_superv = m59,
    n_emp_padre = m24,
    trabajo_madre_fuera = m52,
    establecimiento_basica = m40_01,
    establecimiento_media = m50
  ) |>
  sjmisc::set_na(na = c(-999, -888, -777, -666))

vars_fijas <- c(
  "sexo", "indigena", "indigena_otro",
  "nacionalidad", "nacionalidad_otro", "comuna_nac", "pais_nac",
  "educ_padre", "educ_madre",
  "ocup_padre","ocup_padre_otro", "relac_emp_padre", "n_emp_padre", "trabajo_madre_fuera",
  "asist_teatro", "asist_concierto", "asist_cine", "asist_museos",
  "recibir_libros",
  "establecimiento_basica", "establecimiento_media", "padre_superv"
)

# ---- Propagación longitudinal ANTES de filtrar la ola 7 ----
datos_rellenos <- datos |>
  # Asegura un ordenamiento estricto por encuesta y tiempo
  dplyr::arrange(idencuesta, ola) |> 
  dplyr::group_by(idencuesta) |>
  tidyr::fill(vars_fijas, .direction = "downup") |> 
  dplyr::ungroup()


# Cargar glosas corregidas a mano
tabla_ciuo_padre <- readRDS("Input/data-proc/tabla_ciuo_padre.rds")

tabla_join <- tabla_ciuo_padre |>
  dplyr::filter(!is.na(glosa), nzchar(glosa), !is.na(ciuo_padre_2d)) |>
  dplyr::distinct(glosa, ciuo_padre_2d)

datos_rellenos <- datos_rellenos |>
  dplyr::mutate(glosa = tolower(trimws(as.character(ocup_padre))),
                glosa = if_else(glosa == "no sabe", NA_character_, glosa)) |>
  dplyr::left_join(tabla_join, by = "glosa", relationship = "many-to-one")
# ---- Filtrar Ola 7 y submuestras ----
datos2023 <- datos_rellenos |>
  dplyr::filter(ola == 7) |>
  dplyr::mutate(
    educ_num = as.numeric(as.character(educ)),
    act_num  = as.numeric(as.character(act_princ))
  ) |>
  dplyr::filter(
    act_num %in% 1:3,
    educ_num %in% c(7, 9, 10)
  )
print(vars_fijas)

table(is.na(datos2023$ciuo_padre_2d))

table(datos2023$asist_teatro, useNA = "ifany")

# ---- Capital cultural ----
matriz_cul <- datos2023 |>
  dplyr::select(starts_with("asist"), recibir_libros) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric))   

colSums(is.na(matriz_cul))
sjPlot::tab_corr(matriz_cul, na.deletion = "pairwise", triangle = "lower")

alpha_matriz_cul <- psych::alpha(matriz_cul)
alpha_matriz_cul$total$raw_alpha

datos2023 <- datos2023 |>
  dplyr::mutate(
    cap_cul = rowMeans(
      dplyr::pick(starts_with("asist"), recibir_libros) |>
        dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric)),
      na.rm = TRUE),
    educ_mapadres = pmax(as.numeric(educ_padre),
                         as.numeric(educ_madre),
                         na.rm = TRUE))

sjmisc::descr(datos2023$cap_cul, show = c("range", "mean", "sd", "NA.prc", "n"))
colSums(is.na(datos2023))

datos2023 <- datos2023 |>
  dplyr::mutate(
    ocup_num = suppressWarnings(as.numeric(ocup)),
    ciuo1 = dplyr::case_when(
      ocup_num >= 1000 ~ floor(ocup_num / 1000),
      ocup_num >= 1 & ocup_num <= 9 ~ ocup_num,
      TRUE ~ NA_real_                       
    )
  )

# ---- Recodificar variables y calcular subempleo ----

datos2023 <- datos2023 |>
  dplyr::mutate(
    educ_num = as.numeric(educ),
    educ3 = dplyr::case_when(
      educ_num %in% 1:4        ~ 1,   # hasta media incompleta
      educ_num %in% c(5, 6, 8) ~ 2,   # media completa / superior incompleta
      educ_num %in% c(7, 9, 10) ~ 3   # superior completa
    ),
    sup_comp = dplyr::case_when(
      educ_num %in% c(7, 9, 10)  ~ 1,
      educ_num %in% c(1:6, 8)    ~ 0
    ),

    es_tecnico = educ_num == 7,          # Técnico superior completo
    es_universitario = educ_num %in% c(9, 10),  # Universitaria completa / posgrado
    
    subempleo_prof = dplyr::case_when(
      es_universitario & between(ciuo1, 1, 2) ~ 0,
      es_universitario & between(ciuo1, 3, 9) ~ 1,
      es_tecnico       & between(ciuo1, 1, 4) ~ 0,
      es_tecnico       & between(ciuo1, 5, 9) ~ 1,
      TRUE ~ NA_real_
    ),
   
    nivel_educ_3 = dplyr::case_when(
      educ_num == 7 ~ "1. Técnico superior",
      educ_num == 9 ~ "2. Universidad completa",
      educ_num == 10 ~ "3. Estudios de posgrado (magister o doctorado)",
      TRUE ~ NA_character_
  ),

  educ_padre_niveles = dplyr::case_when(
      educ_mapadres %in% 1:4        ~ "1. Ed. básica o media incompleta",   # hasta media incompleta
      educ_mapadres %in% c(5, 6, 8) ~ "2. Media completa",   # media completa / superior incompleta
      educ_mapadres == 7 ~ "3. Técnico superior completa" ,  # superior completa
      educ_mapadres %in% c(9) ~ "4. Universitaria completa",  # superior completa
      educ_mapadres %in% c(10) ~ "5. Estudios de posgrado "   # superior completa

    ),
    subempleo_prof_lab = case_when(
      subempleo_prof == 0 ~ "No",
      subempleo_prof == 1 ~ "Sí",
      TRUE ~ NA_character_ 
    )
)


# ---- Clase EGP -----
datos2023 <- datos2023 %>%
  mutate(
    # agrupar códigos específicos chilenos 
    ocup_rec = case_when(
      ocup %in% c(2241, 2242, 2243, 2244, 2245) ~ 2240,
      TRUE ~ as.numeric(ocup)
    ),
    
    isco88 = isco08_to_isco88(ocup_rec, label = FALSE),

    isco08_padre = if_else(
     is.na(ciuo_padre_2d), NA_character_,
    paste0(sprintf("%02d", as.integer(ciuo_padre_2d)), "00")
  ),

# luego se convierte a ISCO-88 con DIGCLASS
  isco88_padre = isco08_to_isco88(isco08_padre, label = FALSE),

    self_employed = case_when(
      between(relac_emp, 1, 3) ~ 0,
      between(relac_emp, 4, 5) ~ 1,
      TRUE ~ NA_real_
    ),

    n_emp_nuemerico = case_when(      
      n_emp == 1 ~ 1,   # Una persona
      n_emp == 2 ~ 3,   # De 2 a 4 persona
      n_emp == 3 ~ 7,   # De 5 a 9 personas 
      n_emp == 4 ~ 25,  # De 10 a 49 personas
      n_emp == 5 ~ 100, # De 50 a 199 personas
      n_emp == 6 ~ 200, # 200 o más personas
      TRUE ~ 0
    ),

    self_employed_padre = case_when(
  relac_emp_padre %in% c(1, 2, 3, 7) ~ 0,
  relac_emp_padre %in% c(4, 5)       ~ 1,
  TRUE ~ NA_real_                          # 6 y perdidos
),

n_emp_numerico_padre = case_when(
  relac_emp_padre == 5                 ~ 1,   # trabaja solo (el 0 rompe la función)
  relac_emp_padre == 4                 ~ 10,   # patrón/a: marcador
  padre_superv == 1                    ~ 1,   # asalariado que supervisa
  padre_superv == 2                    ~ 0,   # asalariado sin subordinados
  relac_emp_padre %in% c(1, 2, 3, 7)   ~ 0,   # asalariado sin dato de supervisión
  TRUE                                 ~ NA_real_
),

    # Asignar EGP para encuestado
    egp = isco88_to_egp(
      x = isco88,
      self_employed = self_employed, 
      n_employees = n_emp_nuemerico,
      n_classes = 11,
      label = TRUE,
    ),

    # Asignar EGP para encuestado
    egp_num = isco88_to_egp(
      x = isco88,
      self_employed = self_employed, 
      n_employees = n_emp_nuemerico,
      n_classes = 11,
      label = FALSE,
    ),

    egp_padre = isco88_to_egp(
      x = isco88_padre,
      self_employed = self_employed_padre,
      n_employees = n_emp_numerico_padre,
      n_classes = 11,
      label = TRUE
    ),

    egp_padre_num = isco88_to_egp(
      x = isco88_padre,
      self_employed = self_employed_padre,
      n_employees = n_emp_numerico_padre,
      n_classes = 11,
      label = FALSE
    )

  )

table(is.na(tabla_ciuo_padre$ciuo_padre_2d))

frq(datos2023$egp7_padre_etiqueta)

# ---- Colapsar a 7 clases
# Borra columnas de corridas anteriores (evita que el join las duplique)
datos2023 <- datos2023 %>%
  select(-any_of(c("egp7", "egp7_etiqueta", "egp7_padre", "egp7_padre_etiqueta",
                   "egp7.x", "egp7.y", "egp7_etiqueta.x", "egp7_etiqueta.y",
                   "egp7_f", "egp7_padre_f"
                   )))

# EGP adaptcion Barozet
equivalencias_egp <- tribble(
  ~egp_num, ~egp11,  ~egp7,  ~egp7_etiqueta,                                ~egp3,
   1,       "I",      1,     "1. Clase alta",                               "1. Empresarios y gerentes",
   2,       "II",     2,     "2. Gestión bajo",                             "2. Clases medias",
   3,       "IIIa",   3,     "3. Rutina no-manual",                         "2. Clases medias",
   4,       "IIIb",   3,     "3. Rutina no-manual",                         "2. Clases medias",
   5,       "IVa",    4,     "4. Pequeños propietarios e independientes",   "2. Clases medias",
   6,       "IVb",    4,     "4. Pequeños propietarios e independientes",   "2. Clases medias",
   7,       "V",      5,     "5. Técnicos y supervisores",                  "2. Clases medias",
   8,       "VI",     6,     "6. Trabajadores calificados",                 "3. Obreros",
   9,       "VIIa",   7,     "7. Clase de operarios",                       "3. Obreros",
  10,       "VIIb",   7,     "7. Clase de operarios",                       "3. Obreros",
  11,       "IVc",    7,     "7. Clase de operarios",                       "3. Obreros",
)

equivalencias_padre <- equivalencias_egp %>%
  select(egp_padre_num = egp_num,
         egp7_padre = egp7,
         egp7_padre_etiqueta = egp7_etiqueta,
        egp3_padre = egp3)

etiq_egp7 <- c("1. Clase alta", "2. Gestión bajo", "3. Rutina no-manual",
               "4. Pequeños propietarios e independientes",
               "5. Técnicos y supervisores", "6. Trabajadores calificados",
               "7. Clase de operarios")

datos2023 <- datos2023 %>%
  mutate(
    egp_num       = as.numeric(egp_num),         
    egp_padre_num = as.numeric(egp_padre_num)
  ) %>%
  left_join(select(equivalencias_egp, egp_num, egp7, egp7_etiqueta),
            by = "egp_num") %>%
  left_join(equivalencias_padre, by = "egp_padre_num") %>%
  mutate(
    # Factores con las 7 categorías (se ven aunque tengan 0 casos)
    egp7_f       = factor(egp7,       levels = 1:7, labels = etiq_egp7),
    egp7_padre_f = factor(egp7_padre, levels = 1:7, labels = etiq_egp7)
  )

sjmisc::frq(datos2023$egp7_padre_etiqueta)


matriz_origen <- datos2023 |>
  dplyr::select(subempleo_prof, egp_padre_num, educ_mapadres, cap_cul, sexo, edad) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric))   

colSums(is.na(matriz_cul))

# ---- Guardar datos ----

saveRDS(datos2023, "Input/data-proc/datos2023.rds")
