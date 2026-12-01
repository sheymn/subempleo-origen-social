library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)

load(url("https://dataverse.harvard.edu/api/access/datafile/10797987"))


datos_rellenos <- elsoc_long_2016_2023 |>
  transmute(
    idencuesta,
    ola             = as.numeric(as.character(ola)),
    act_princ       = as.numeric(as.character(m02)),
    educ            = as.numeric(as.character(m01)),
    educ_padre      = as.numeric(as.character(m27)),
    ocup_padre      = as.character(m57),
    relac_emp_padre = as.numeric(as.character(m58)),   # m58
    padre_superv    = as.numeric(as.character(m59))    # m59
  ) |>
  mutate(
    educ_padre      = if_else(educ_padre < 0, NA_real_, educ_padre),
    relac_emp_padre = if_else(relac_emp_padre < 0, NA_real_, relac_emp_padre),
    padre_superv    = if_else(padre_superv < 0, NA_real_, padre_superv),
    ocup_padre      = if_else(ocup_padre %in% c("-999", "-888", "-777", "-666"),
                              NA_character_, ocup_padre)
  ) |>
  arrange(idencuesta, ola) |>
  group_by(idencuesta) |>
  fill(educ_padre, ocup_padre, relac_emp_padre, padre_superv, .direction = "downup") |>
  ungroup()


# Chequeo: debe haber datos en la ola 6
datos_rellenos |>
  filter(ola == 6) |>
  summarise(con_ocup_padre = sum(!is.na(ocup_padre)),
            con_educ_padre = sum(!is.na(educ_padre)))

# 1. Glosas únicas de la ola 6 (ocupados con educación superior)
ola6 <- datos_rellenos |>
  filter(
    ola == 6,
    act_princ %in% 1:3,        # ocupados
    educ %in% c(7, 9, 10)      # educación superior
  ) |>
  mutate(glosa = tolower(trimws(ocup_padre)))

glosas <- ola6 |>
  filter(!is.na(glosa), nzchar(glosa), glosa != "no sabe") |>
  distinct(glosa)

nrow(glosas)  # debe ser > 0

# 2. Consultar la API en tandas de 50
tandas <- split(glosas$glosa, ceiling(seq_len(nrow(glosas)) / 50))

res <- lapply(tandas, function(x) {
  r <- POST("https://rapps.ine.cl:9292/predict",
            body = list(text = I(x), classification = "ciuo", digits = 2),
            encode = "json")
  stop_for_status(r)
  p <- fromJSON(content(r, "text", encoding = "UTF-8"))
  data.frame(cod_final = as.character(p$cod_final), prob = as.numeric(p$prob))
})

# 3. Unir resultados
resultado <- bind_cols(glosas, bind_rows(res))
head(resultado)

# 4. Llevar los códigos a la base de la ola 6
elsoc_ola6 <- ola6 |>
  left_join(resultado, by = "glosa")

# 5. Revisar a mano (con educación del padre como pista)
contexto <- elsoc_ola6 |>
  filter(!is.na(glosa), nzchar(glosa)) |>
  group_by(glosa) |>
  summarise(
    n = n(),
    educ_padre = paste(sort(unique(na.omit(educ_padre))), collapse = "/"),
    cod_final = first(cod_final),
    prob = round(first(prob), 3),
    cod_corregido = "",
    .groups = "drop"
  ) |>
  arrange(prob, desc(n))


limpiar_cod <- function(x) {
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "nan", "NULL")] <- NA_character_
  x
}

write.csv(contexto, "Input/data-proc/glosas_revision.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

# 7. Leer la revisión
revisado <- read.csv("Input/data-proc/glosas_revision_revisados.csv", colClasses = "character",
                     encoding = "UTF-8", na.strings = "") |>
  mutate(
    cod_final     = limpiar_cod(cod_final),
    cod_corregido = trimws(cod_corregido),
    ciuo_final = case_when(
      cod_corregido == "NA"  ~ NA_character_,
      !is.na(cod_corregido)  ~ cod_corregido,
      TRUE                   ~ cod_final
    ),
    estado = case_when(
      cod_corregido == "NA"  ~ "invalida",
      !is.na(cod_corregido)  ~ "corregida",
      TRUE                   ~ "aceptada"
    )
  ) |>
  select(glosa, ciuo_final, estado)

# 8. Unir con la ola 6
elsoc_ola6 <- ola6 |>
  left_join(revisado, by = "glosa") |>
  left_join(select(resultado, glosa, cod_api = cod_final), by = "glosa") |>
  mutate(
    estado = coalesce(estado, "api_sin_revisar"),
    cod_tmp = case_when(
      estado == "invalida"        ~ NA_character_,
      estado == "api_sin_revisar" ~ limpiar_cod(cod_api),
      TRUE                        ~ ciuo_final
    ),
    cod_num = suppressWarnings(as.integer(cod_tmp)),
    ciuo_padre_2d = if_else(is.na(cod_num), NA_character_, sprintf("%02d", cod_num))
  ) |>
  select(-ciuo_final, -cod_api, -cod_tmp, -cod_num)

# 9. Tabla final y guardado (igual que antes)
tabla_ciuo_padre <- elsoc_ola6 |>
  distinct(glosa, ciuo_padre_2d, estado)

saveRDS(tabla_ciuo_padre, "Input/data-proc/tabla_ciuo_padre.rds")

tabla_vieja <- readRDS("Input/data-proc/tabla_ciuo_padre.rds")

glosas_nuevas <- datos_rellenos |>
  filter(ola == 7, act_princ %in% 1:3, educ %in% c(7, 9, 10)) |>
  mutate(glosa = tolower(trimws(ocup_padre))) |>
  filter(!is.na(glosa), nzchar(glosa), glosa != "no sabe") |>
  distinct(glosa) |>
  filter(!glosa %in% tabla_vieja$glosa)

nrow(glosas_nuevas)

tandas <- split(glosas_nuevas$glosa, ceiling(seq_len(nrow(glosas_nuevas)) / 50))

res <- lapply(tandas, function(x) {
  r <- POST("https://rapps.ine.cl:9292/predict",
            body = list(text = I(x), classification = "ciuo", digits = 2),
            encode = "json")
  stop_for_status(r)
  p <- fromJSON(content(r, "text", encoding = "UTF-8"))
  data.frame(cod_final = as.character(p$cod_final), prob = as.numeric(p$prob))
})

stopifnot(nrow(glosas_nuevas) == nrow(bind_rows(res)))
resultado_nuevo <- bind_cols(glosas_nuevas, bind_rows(res))
head(resultado_nuevo)

contexto_nuevo <- datos_rellenos |>
  filter(ola == 7, act_princ %in% 1:3, educ %in% c(7, 9, 10)) |>
  mutate(glosa = tolower(trimws(ocup_padre))) |>
  inner_join(resultado_nuevo, by = "glosa") |>
  group_by(glosa) |>
  summarise(
    n               = n(),
    relac_emp_padre = paste(sort(unique(na.omit(relac_emp_padre))), collapse = "/"),  # m58
    padre_superv    = paste(sort(unique(na.omit(padre_superv))), collapse = "/"),     # m59
    educ_padre      = paste(sort(unique(na.omit(educ_padre))), collapse = "/"),
    cod_final       = first(cod_final),
    prob            = round(first(prob), 3),
    cod_corregido   = "",
    .groups = "drop"
) |>
  arrange(prob, desc(n))

write.csv(contexto_nuevo, "Input/data-proc/glosas_revision_nuevas.csv",
          row.names = FALSE, fileEncoding = "UTF-8")

limpiar_cod <- function(x) {
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "nan", "NULL")] <- NA_character_
  x
}

tabla_nueva <- read.csv("Input/data-proc/glosas_revision_nuevas_revisado.csv", colClasses = "character",
                        encoding = "UTF-8", na.strings = "") |>
  mutate(
    cod_final     = limpiar_cod(cod_final),
    cod_corregido = trimws(cod_corregido),
    cod_tmp = case_when(
      cod_corregido == "NA" ~ NA_character_,
      !is.na(cod_corregido) ~ cod_corregido,
      TRUE                  ~ cod_final
    ),
    estado = case_when(
      cod_corregido == "NA" ~ "invalida",
      !is.na(cod_corregido) ~ "corregida",
      TRUE                  ~ "aceptada"
    ),
    cod_num       = suppressWarnings(as.integer(cod_tmp)),
    ciuo_padre_2d = if_else(is.na(cod_num), NA_character_, sprintf("%02d", cod_num))
  ) |>
  select(glosa, ciuo_padre_2d, estado)

# Chequeos
nrow(tabla_nueva)                      # debe ser 67
count(tabla_nueva, estado)             # cuántas aceptadas / corregidas / inválidas

tabla_ciuo_padre <- bind_rows(tabla_vieja, tabla_nueva) |>
  distinct(glosa, .keep_all = TRUE)

nrow(tabla_ciuo_padre)                 # debe ser 424 + 67 = 491 (si no había repetidas)

saveRDS(tabla_ciuo_padre, "Input/data-proc/tabla_ciuo_padre.rds")
