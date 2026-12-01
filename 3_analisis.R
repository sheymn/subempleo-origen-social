if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(
  dplyr, tidyr, ggplot2, sjmisc, sjPlot, corrplot, psych, kableExtra, 
  stargazer, ggthemes, showtext, broom, rempsyc, modelsummary, DIGCLASS, labelled, scales, marginaleffects, performance
)

# Cargar datos
datos2023 <- readRDS("datos2023.rds")

# ---- Recodificar variables ----
datos2023$sexo <- factor(datos2023$sexo,
                         levels = c(1, 2),
                         labels = c("Hombre", "Mujer"))

var_label(datos2023) <- list(
  egp7_padre_etiqueta = "Clase del padre (EGP7)",
  egp3_padre          = "Clase del padre (EGP3)",
  cap_cul             = "Capital cultural a los 14 años",
  educ_padre_niveles   = "Nivel educativo de padre/madre",
  nivel_educ_3        = "Nivel educativo",
  edad                = "Edad",
  sexo                = "Sexo"
)

# ---- Descriptivos ----
frq(datos2023$act_princ)


frq(datos2023$egp7_padre_etiqueta)

descriptivos <- table1::table1(
  ~ egp7_padre_etiqueta + cap_cul + educ_padre_niveles + nivel_educ_3 +
    edad + sexo, data = datos2023)

cap_cul_hist <- ggplot(datos2023, aes(x = cap_cul)) +
  geom_histogram(binwidth = 0.1) + 
  scale_x_continuous(breaks = seq(1, 5, by = 0.5)) + 
  theme_bw()

ggsave("cap_cul_hist.png", plot = cap_cul_hist, width = 6, height = 4, dpi = 300)


# ---- Analisis Bivariado ----

## ---- matriz de correlaciones ----
matriz_origen <- datos2023 |>
  dplyr::select(subempleo_prof, egp_padre_num, educ_mapadres, cap_cul, sexo, edad) |>
  dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric))   

tab_corr(
  matriz_origen, 
  na.deletion = "pairwise", 
  triangle = "lower",
  # 1. Nombres manuales 
  var.labels = c("Subempleo Profesional", "Clase social del padre", 
  "Nivel educativo de los padres", "Capital Cultural", "Sexo", "Edad"),
   title = "Correlaciones entre subempleo profesional, origen social y variables de control",
)

## ---- tablas de contingencia ----
sjPlot::tab_xtab(datos2023$nivel_educ_3, datos2023$subempleo_prof_lab, show.row.prc = TRUE, show.col.prc = TRUE)

sjPlot::tab_xtab(datos2023$educ_padre_niveles, datos2023$subempleo_prof_lab, show.row.prc = TRUE, show.col.prc = TRUE)

sjPlot::tab_xtab(datos2023$egp3_padre, datos2023$subempleo_prof_lab, show.row.prc = TRUE, show.col.prc = TRUE)

sjPlot::tab_xtab(datos2023$educ_mapadres, datos2023$subempleo_prof, show.row.prc = TRUE, show.col.prc = TRUE)

sjPlot::tab_xtab(datos2023$cap_cul, datos2023$subempleo_prof_lab, show.row.prc = TRUE, show.col.prc = TRUE)

## ---- educacion de los padres y subempleo ----

ggplot(datos2023, aes(fill = subempleo_prof_lab, y = educ_padre_niveles )) +
  geom_bar(position = "dodge")  +
  labs(
    y = "Nivel educativo de padre o madre",
    fill = "Subempleo",
    title = "Subempleo según educación de padre o madre"
  ) + theme_minimal() + 
  theme(
    plot.title = element_text(face = "bold", size = 16, margin = margin(b = 12)),
    axis.title.y = element_text(face = "italic", size = 11, margin = margin(r = 50)),
    axis.title.x = element_text(face = "italic", size = 11, margin = margin(t = 12)),
    
    # Márgenes: arriba, derecha, abajo, izquierda (aumentamos 'l' a 30)
    plot.margin = margin(t = 20, r = 30, b = 20, l = 30)
  )

ggplot(datos2023, aes(fill = subempleo_prof_lab, y = educ_padre_niveles)) +
  geom_bar(position = "dodge") + 
  labs(
    y = "Nivel educativo de padre o madre",
    fill = "Subempleo",
    title = "Subempleo según educación de padre o madre"
  ) + 
  
  theme_minimal() + 
  theme(    
    plot.title = element_text(face = "bold", size = 12, margin = margin(b = 12)),
    
    # Ejes y márgenes ajustados
    axis.title.y = element_text(face = "italic", size = 11, margin = margin(r = 50)),
    axis.title.x = element_text(face = "italic", size = 11, margin = margin(t = 12)),
    plot.margin  = margin(t = 20, r = 30, b = 20, l = 30)
  )

ggplot(datos2023, aes(y = educ_padre_niveles, fill = subempleo_prof_lab)) +
  geom_bar(position = "dodge", linewidth = 0.2) +
  labs(
    y = "Nivel educativo de padre o madre",
    fill = "Subempleo",
    title = "Subempleo según educación de padre o madre"
  ) + 
  theme_minimal() + 
  theme(
    plot.title   = element_text(face = "bold", size = 12, margin = margin(b = 12)),
    axis.title.y = element_text(face = "italic", size = 11, margin = margin(r = 60)),
    axis.title.x = element_text(face = "italic", size = 11, margin = margin(t = 12)),
    plot.margin  = margin(t = 20, r = 30, b = 20, l = 30)
  )

chi_results <- chisq.test(table(datos2023$educ_padre_niveles, datos2023$subempleo_prof))

test <- chisq.test(tabla)
chi_results$stdres

residuos <- round(chi_results$stdres, 2)

mi_tabla <- chi_results$observed

tabla_final <- matrix(
  paste0(mi_tabla, " (", residuos, ")"), 
  nrow = nrow(mi_tabla), 
  dimnames = dimnames(mi_tabla)
)

kbl(tabla_final, format = "html", align = "c") %>%
  kable_classic(full_width = FALSE, html_font = "Arial")

## ---- Capital cultural y subempleo ----
cor.test(datos2023$cap_cul, datos2023$subempleo_prof, method = "spearman")

tidy(cor.test(datos2023$cap_cul, datos2023$subempleo_prof, method = "spearman", exact = FALSE)) %>%
  nice_table()
  
graf_capcul_subemp <- ggplot(subset(datos2023, !is.na(subempleo_prof_lab) & !is.na(cap_cul)), 
       aes(x = subempleo_prof_lab, y = cap_cul, fill = subempleo_prof_lab)) +
  geom_violin() + geom_boxplot(width=0.1, color="black", alpha=0.2) +
  labs(
    x = "Subempleo profesional",
    y = "Capital cultural",
    title = "Capital cultural según subempleo profesional",
    fill = "Subempleo"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0, size = 12, margin = margin(b = 10)), # Título en negrita a la izquierda estilo APA
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "plain", size = 11),
  )

ggsave("graf_capcul_subemp.png", plot = graf_capcul_subemp, width = 6, height = 4, dpi = 300)

## ---- clase de origen y subempleo ----

df <- subset(datos2023, !is.na(subempleo_prof))
df$subempleo_prof <- factor(df$subempleo_prof)

ggplot(df, aes(y = egp3_padre, fill = subempleo_prof)) +
  geom_bar(position = "fill", width = 0.55) +
  geom_text(
    stat = "count",
    aes(
      label = percent(
        after_stat(count) / ave(after_stat(count), after_stat(y), FUN = sum),
        accuracy = 0.1
      )
    ),
    position = position_fill(vjust = 0.5),
    size = 3.5
  ) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    y = "Clase social del padre/madre (EGP-3)",
    x = "Porcentaje",
    fill = "Subempleo",
    title = "Subempleo profesional según esquema EGP-3"
  ) +
  theme_minimal()

ggplot(df, aes(y = egp7_padre_etiqueta, fill = subempleo_prof)) +
  geom_bar(position = "fill", width = 0.55) +
  geom_text(
    stat = "count",
    aes(
      label = percent(
        after_stat(count) / ave(after_stat(count), after_stat(y), FUN = sum),
        accuracy = 0.1
      )
    ),
    position = position_fill(vjust = 0.5),
    size = 3.5
  ) +
  scale_x_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    y = "Clase social del padre/madre (EGP-3)",
    x = "Porcentaje",
    fill = "Subempleo",
    title = "Subempleo profesional según esquema EGP-3"
  ) +
  theme_minimal()

tabla <- table(datos2023$egp7_padre , datos2023$subempleo_prof_lab)
chi_results_egp <- chisq.test(tabla)
chi_results_egp$stdres

chi_results_egp

tidy(chi_results_egp) %>% nice_table()

# ---- Modelo de regresión ----

# filtrar solo datos cmpletos
datos_analisis <- datos2023 %>%
  select(
    subempleo_prof, 
    educ_padre_niveles, 
    cap_cul, 
    nivel_educ_3, 
    sexo, 
    edad, 
    egp7_padre_etiqueta,
    egp3_padre
  ) %>%
  na.omit()

# Verificar cuántos casos sobrevivieron y cuántos se perdieron
nrow(datos_analisis) # Este será tu N definitivo para todos los modelos

# 1. Convertir de texto a factor
datos_analisis$egp7_padre_etiqueta <- as.factor(datos_analisis$egp7_padre_etiqueta)
table(datos_analisis$subempleo_prof, useNA = "ifany")
# 2. Cambiar el grupo de referencia a "3. Obreros"
datos_analisis$egp7_padre_etiqueta <- relevel(datos_analisis$egp7_padre_etiqueta, ref = "7. Clase de operarios")

datos_analisis$egp7_padre_etiqueta <- relevel(datos_analisis$egp7_padre_etiqueta, ref = "7. Clase de operarios")


datos_analisis <- datos_analisis %>%
  mutate(
    educ_padre_4 = case_when(
      substr(educ_padre_niveles, 1, 1) == "5" ~ "4. Universitaria o más",
      substr(educ_padre_niveles, 1, 1) == "4" ~ "4. Universitaria o más",
      TRUE ~ educ_padre_niveles
    )
  )

datos_analisis <- datos_analisis %>%
  mutate(
    nivel_educ_2 = ifelse(nivel_educ_3 == "1. Menos que universidad",
                          "No univ.", "Univ. o más")
  )

frq(datos_analisis$nivel_educ_2)

levels(datos_analisis$sexo)
frq(datos_analisis$egp3_padre)
# 3. Verificar que " Obreros" aparezca en primer lugar
levels(datos_analisis$egp7_padre_etiqueta)
m1 <- glm(subempleo_prof ~ sexo + edad , family = binomial, data = datos_analisis)
m2 <- update(m1, . ~ . + educ_padre_niveles)
m3 <- update(m1, . ~ . + cap_cul )
m4 <- update(m1, . ~ . + egp7_padre_etiqueta)
m5 <- update(m1, . ~ . + educ_padre_niveles + cap_cul + egp7_padre_etiqueta)
m6 <- update(m5, . ~ . + nivel_educ_3)

m7 <- update(m1, . ~ . + nivel_educ_3)
m8 <- glm(subempleo_prof ~ sexo + edad + educ_padre_niveles + cap_cul + egp3_padre * nivel_educ_3, family = binomial, data = datos_analisis)


models <- list(
  "(1)" = m1,
  "(2)" = m2,
  "(3)" = m3,
  "(4)" = m4,
  "(5)" = m5,
  "(6)" = m6
)

extraer_r2_paquete <- function(modelo) {
  # Extrae directamente los índices usando las funciones del paquete
  cs <- r2_coxsnell(modelo)
  nk <- r2_nagelkerke(modelo)
  
  # Devolver redondeado a 3 decimales
  return(c(round(cs, 3), round(nk, 3)))
}

# 2. Aplicar la función a tu lista de 6 modelos
valores_r2 <- sapply(models, extraer_r2_paquete)

# 3. Crear el bloque de filas adicionales
filas_adicionales <- list(
  c("Cox-Snell R<sup>2</sup>", format(valores_r2[1, ], nsmall = 3)),
  c("Nagelkerke R<sup>2</sup>",  format(valores_r2[2, ], nsmall = 3))
)

# Odds ratios, errores estándar (método delta) y valores p, uno por modelo
or <- lapply(models, function(m) exp(coef(m)))

se <- lapply(models, function(m) summary(m)$coefficients[, "Std. Error"])

p <- lapply(models, function(m) summary(m)$coefficients[, "Pr(>|z|)"])

stargazer(models,
          type = "html", out = "regresion_or.htm",
          coef = or, se = se, p = p, # <--- Usar los SE originales aquí
          star.cutoffs = c(.1, .05, .01),
          dep.var.caption = "",
          dep.var.labels = "Subempleo por calificación",
          order = c("sexo", "edad",
                    "educ_padre_niveles", "cap_cul",
                    "egp7_padre_etiqueta",
                    "nivel_educ_3"),
          covariate.labels = c(
            "Sexo (Ref: Hombre)",
            "Edad (Años)",
            "Educación de los padres: Media completa (Ref: básica o media incompleta o sin educación)  ",
            "Educación de los padres: Técnico superior",
            "Educación de los padres: Universitaria completa",
            "Educación de los padres: Estudios de posgrado",
            "Capital cultural a los 14 años",
            "Clase social padre: Clase alta (Ref: Clase operaria)",
            "Clase social padre: Gestión bajo",
            "Clase social padre: Rutina no-manual",
            "Clase social padre: Pequeños propietarios e indep.",
            "Clase social padre: Técnicos y supervisores",
            "Clase social padre: Trabajadores calificados",
            "Nivel educativo: Universidad completa (Ref: Educación técnico-profesional)",
            "Nivel educativo: Posgrado (magíster o doctorado)",
            "Constante"),
          omit.stat = c("ll", "aic"),
          digits = 3, no.space = TRUE,
          notes = "Odds ratios; errores estándar originales en escala log-odds entre paréntesis.",
          notes.align = "l",
          add.lines = filas_adicionales,
          single.row = TRUE)



stargazer(models,
          type = "html", out = "regresion_logodds.htm",
          star.cutoffs = c(.1, .05, .01),
          dep.var.caption = "",
          dep.var.labels = "Subempleo por calificación",
          order = c("sexo", "edad", 
                    "educ_padre_niveles", "cap_cul", 
                    "egp7_padre_etiqueta", 
                    "nivel_educ_3"),        
          covariate.labels = c(
            "Sexo (Ref: Hombre)",
            "Edad (Años)",
            "Educación de los padres: Media completa (Ref: básica o media incompleta o sin educación)  ",
            "Educación de los padres: Técnico superior",
            "Educación de los padres: Universitaria completa",
            "Educación de los padres: Estudios de posgrado",
            "Capital cultural a los 14 años",
            "Clase social padre: Clase alta (Ref: Clase operaria)",
            "Clase social padre: Gestión bajo",
            "Clase social padre: Rutina no-manual",
            "Clase social padre: Pequeños propietarios e indep.",
            "Clase social padre: Técnicos y supervisores",
            "Clase social padre: Trabajadores calificados",
            "Nivel educativo: Universidad completa (Ref: Educación técnico-profesional)",
            "Nivel educativo: Posgrado (magíster o doctorado)",
            "Constante"),
          omit.stat = c("ll", "aic"),
          digits = 3, no.space = TRUE,
          notes = "Coeficientes de regresión logística (log odds); errores estándar entre paréntesis.",
          notes.align = "l",
          add.lines = filas_adicionales,
          single.row = TRUE)

report::report(m7)

frq(datos2023$educ_mapadres)


stargazer(m7,
          type = "html", out = "regresion_educ.htm",
          star.cutoffs = c(.1, .05, .01),
          dep.var.caption = "",
          dep.var.labels = "(7)",
          order = c("sexo", "edad",  
                    "nivel_educ_3"),        
          covariate.labels = c(
            "Sexo (Ref: Hombre)",
            "Edad (Años)",
            "Nivel educativo: Universidad completa (Ref: Educación técnico-profesional)",
            "Nivel educativo: Posgrado (magíster o doctorado)",
            "Constante"),
          omit.stat = c("ll", "aic"),
          digits = 3, no.space = TRUE,
          notes = "Coeficientes de regresión logística (log odds); errores estándar entre paréntesis.",
          notes.align = "l",
          add.lines = filas_adicionales,
          single.row = TRUE)


stargazer(m7,
          type = "html", out = "regresion_educ.htm",
          star.cutoffs = c(.1, .05, .01),
          dep.var.caption = "",
          dep.var.labels = "(7)",
          order = c("sexo", "edad",  
                    "nivel_educ_3"),        
          covariate.labels = c(
            "Sexo (Ref: Hombre)",
            "Edad (Años)",
            "Nivel educativo: Universidad completa (Ref: Educación técnico-profesional)",
            "Nivel educativo: Posgrado (magíster o doctorado)",
            "Constante"),
          omit.stat = c("ll", "aic"),
          digits = 3, no.space = TRUE,
          notes = "Coeficientes de regresión logística (log odds); errores estándar entre paréntesis.",
          notes.align = "l",
          add.lines = filas_adicionales,
          single.row = TRUE)

stargazer(m7,
          type = "html", 
          out = "regresion_educ.htm",
          # 1. Transformación a Odds Ratios e Intervalos de Confianza
          apply.coef = exp,
          ci = FALSE,
          apply.ci = exp,
          t.auto = FALSE,
          p.auto = FALSE,
          # 2. Configuración visual y etiquetas del usuario
          star.cutoffs = c(.1, .05, .01),
          dep.var.caption = "",
          dep.var.labels = "(7)",
          order = c("sexo", "edad", "nivel_educ_3"),        
          covariate.labels = c(
            "Sexo (Ref: Hombre)",
            "Edad (Años)",
            "Nivel educativo: Universidad completa (Ref: Educación técnico-profesional)",
            "Nivel educativo: Posgrado (magíster o doctorado)",
            "Constante"),
          omit.stat = c("ll", "aic"),
          digits = 3, 
          no.space = TRUE,
          # 3. Nota actualizada a la nueva métrica
          notes = "Odds Ratios (OR); errores estándar en escala log-odds entre paréntesis",
          notes.align = "l",
          add.lines = filas_adicionales,
          single.row = TRUE)






