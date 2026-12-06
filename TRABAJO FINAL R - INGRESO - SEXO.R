# ============================================================
# TRABAJO FINAL DE R
# Brecha de ingresos laborales por educación y sexo
# Fuente: INEI - ENAHO 2024, módulo 500 (Empleo e Ingresos)
# ============================================================

# Instalar UNA SOLA VEZ desde la consola (no dentro del script):
install.packages(c("haven", "dplyr", "ggplot2", "stringr", "scales", "GGally"))

library(haven); library(dplyr); library(ggplot2)
library(stringr); library(scales)
library(GGally)   # para la matriz de correlaciones (gráfico 11)

setwd("C:/Users/ANTHONELLA/Documents/OFIMÁTICA/MÓDULO 4 - R")

# ------------------------------------------------------------
# 1. DATOS: ocupados con ingreso laboral positivo
# ------------------------------------------------------------
df <- read_dta("enaho01a-2024-500.dta") |>
  filter(ocu500 == 1, i524a1 > 0) |>
  transmute(
    ingreso = i524a1 / 12,                       # ingreso mensual (S/)
    sexo    = factor(as.numeric(p207), levels = c(1, 2),
                     labels = c("Hombre", "Mujer")),
    edad    = as.numeric(p208a),
    cod     = as.numeric(p301a),                 # código de nivel educativo
    peso    = as.numeric(fac500a)                # factor de expansión
  ) |>
  filter(!is.na(cod), cod %in% 1:11, !is.na(peso), !is.na(edad)) |>
  mutate(
    nivel = case_when(
      cod <= 4  ~ "Hasta primaria",
      cod == 5  ~ "Secundaria incompleta",
      cod == 6  ~ "Secundaria completa",
      cod <= 8  ~ "Superior no univ.",
      cod <= 10 ~ "Superior univ.",
      cod == 11 ~ "Posgrado"
    ),
    nivel = factor(nivel, levels = c("Hasta primaria", "Secundaria incompleta",
                                     "Secundaria completa", "Superior no univ.",
                                     "Superior univ.", "Posgrado")),
    grupo_edad = cut(edad, breaks = c(13, 24, 34, 44, 54, 64, Inf),
                     labels = c("14-24", "25-34", "35-44",
                                "45-54", "55-64", "65+"))
  )

glimpse(df)   # revisar que las variables salieron bien

# ------------------------------------------------------------
# 2. FUNCIONES Y ESTILO
# ------------------------------------------------------------
med_pond <- function(x, w) {                      # mediana ponderada
  o <- order(x); x <- x[o]; w <- w[o]
  x[which(cumsum(w) >= sum(w) / 2)[1]]
}

pal <- c("Hombre" = "#00B4D8", "Mujer" = "#9B5DE5")   # celeste y lila
cap <- "Fuente: INEI - ENAHO 2024, módulo 500. Elaboración propia."

# paleta por nivel educativo (de menor a mayor educación)
pal_niv <- c("Hasta primaria"        = "#FFD23F",
             "Secundaria incompleta" = "#7FE0C4",
             "Secundaria completa"   = "#2EC4B6",
             "Superior no univ."     = "#48CAE4",
             "Superior univ."        = "#B388EB",
             "Posgrado"              = "#7B2FF7")

theme_set(
  theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 16, color = "#2B1B54"),
          plot.subtitle = element_text(color = "grey35", margin = margin(b = 10)),
          plot.caption = element_text(color = "grey45", size = 9, hjust = 0),
          plot.title.position = "plot",
          plot.caption.position = "plot",
          plot.background = element_rect(fill = "#FBFAFF", color = NA),
          plot.margin = margin(14, 18, 10, 14),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#E6E2F5", linewidth = 0.4),
          axis.title = element_text(color = "grey25", face = "bold", size = 10.5),
          axis.text = element_text(color = "grey25"),
          strip.text = element_text(face = "bold", size = 12, color = "#2B1B54"),
          legend.position = "top",
          legend.text = element_text(size = 11))
)

# ------------------------------------------------------------
# 3. TABLAS BASE
# ------------------------------------------------------------
med_global <- med_pond(df$ingreso, df$peso)

seg <- df |>
  group_by(nivel, sexo) |>
  summarise(mediana  = med_pond(ingreso, peso),
            ocupados = sum(peso),
            n = n(), .groups = "drop") |>
  mutate(pct = ocupados / sum(ocupados))

brecha <- seg |>
  group_by(nivel) |>
  summarise(brecha_mujer = 1 - mediana[sexo == "Mujer"] / mediana[sexo == "Hombre"])

# ------------------------------------------------------------
# 4. GRÁFICO 1 (univariado): distribución del ingreso
# ------------------------------------------------------------
g1 <- ggplot(df, aes(ingreso, weight = peso)) +
  geom_histogram(aes(y = after_stat(density), fill = after_stat(x)), bins = 50,
                 color = "white", linewidth = 0.2, alpha = 0.95) +
  geom_density(color = "#2B1B54", linewidth = 1.2) +
  geom_vline(xintercept = med_global, linetype = "dashed",
             color = "#FF9F1C", linewidth = 1.2) +
  annotate("label", x = med_global, y = Inf, hjust = -0.1, vjust = 1.6,
           color = "#E08600", fill = "white", fontface = "bold", size = 4,
           label = paste0("Mediana: S/ ", comma(round(med_global)))) +
  scale_fill_gradientn(colours = c("#FFE066", "#2EC4B6", "#48CAE4", "#7B2FF7"), guide = "none") +
  scale_x_log10(labels = label_comma(prefix = "S/ ")) +
  labs(title = "El ingreso laboral es muy desigual y asimétrico",
       subtitle = "Distribución del ingreso mensual de los ocupados (escala logarítmica, ponderada)",
       x = "Ingreso laboral mensual", y = "Densidad", caption = cap)

# ------------------------------------------------------------
# 5. GRÁFICO 2 (univariado): ocupados por nivel educativo
# ------------------------------------------------------------
g2 <- df |>
  group_by(nivel) |>
  summarise(ocupados = sum(peso), .groups = "drop") |>
  mutate(pct = ocupados / sum(ocupados)) |>
  ggplot(aes(nivel, pct, fill = nivel)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)),
            hjust = -0.15, fontface = "bold", color = "grey20") +
  scale_fill_manual(values = pal_niv, guide = "none") +
  scale_x_discrete(limits = rev) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
  coord_flip() +
  labs(title = "¿Dónde se concentran los ocupados?",
       subtitle = "Porcentaje de ocupados por nivel educativo (ponderado)",
       x = NULL, y = "% de ocupados", caption = cap)

# ------------------------------------------------------------
# 6. GRÁFICO 3 (bivariado): ingreso por educación y sexo
# ------------------------------------------------------------
g3 <- ggplot(df, aes(nivel, ingreso, fill = sexo, color = sexo)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.7, alpha = 0.55,
               linewidth = 0.7, outlier.alpha = 0.10, outlier.size = 0.7) +
  stat_summary(aes(group = sexo), fun = median, geom = "point",
               position = position_dodge(0.8), shape = 21, size = 2.6,
               fill = "white", stroke = 1) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_color_manual(values = pal, name = NULL) +
  scale_x_discrete(limits = rev) +
  scale_y_log10(labels = label_comma(prefix = "S/ ")) +
  coord_flip() +
  labs(title = "El ingreso sube con la educación, pero no igual para todos",
       subtitle = "Ingreso laboral mensual por nivel educativo y sexo (escala logarítmica)",
       x = NULL, y = "Ingreso laboral mensual", caption = cap)

# ------------------------------------------------------------
# 7. GRÁFICO 4 (bivariado): brecha de género (medianas ponderadas)
# ------------------------------------------------------------
g4 <- ggplot(seg, aes(mediana, nivel)) +
  geom_line(aes(group = nivel), color = "#D9D2EE", linewidth = 2.2, lineend = "round") +
  geom_point(aes(fill = sexo), size = 6, shape = 21, color = "white", stroke = 1.2) +
  geom_text(aes(label = paste0("S/ ", comma(round(mediana))), color = sexo),
            vjust = -1.4, size = 3.5, fontface = "bold", show.legend = FALSE) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_color_manual(values = pal, name = NULL) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.05, 0.12))) +
  labs(title = "La brecha de género persiste en todos los niveles",
       subtitle = "Ingreso mediano mensual por nivel educativo y sexo (ponderado)",
       x = "Ingreso mediano mensual", y = NULL, caption = cap)

# ------------------------------------------------------------
# 8. GRÁFICO 5 (bivariado): ingreso por edad y sexo
# ------------------------------------------------------------
edad_sexo <- df |>
  group_by(grupo_edad, sexo) |>
  summarise(mediana = med_pond(ingreso, peso), .groups = "drop")

g5 <- ggplot(edad_sexo, aes(grupo_edad, mediana, color = sexo, group = sexo)) +
  geom_area(aes(fill = sexo), alpha = 0.10, position = "identity", color = NA) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 4, shape = 21, fill = "white", stroke = 1.6) +
  geom_text(aes(label = comma(round(mediana))), vjust = -1.3,
            size = 3.4, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = pal, name = NULL) +
  scale_fill_manual(values = pal, guide = "none") +
  scale_y_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.02, 0.15))) +
  labs(title = "El ingreso crece con la edad, y los hombres ganan más en casi todas",
       subtitle = "Ingreso mediano mensual por grupo de edad y sexo (ponderado)",
       x = "Grupo de edad", y = "Ingreso mediano mensual", caption = cap)

# ------------------------------------------------------------
# 9. GRÁFICO 6: PRIORIZACIÓN del segmento
# Criterio: ingreso mediano bajo la mediana global y mayor número de ocupados
# ------------------------------------------------------------
prior <- seg |>
  filter(mediana < med_global) |>
  arrange(desc(ocupados)) |>
  slice(1)

g6 <- ggplot(seg, aes(mediana, nivel, size = ocupados, color = sexo)) +
  geom_vline(xintercept = med_global, linetype = "dashed", color = "grey40") +
  geom_point(alpha = 0.75) +
  # aro negro que resalta el segmento prioritario
  geom_point(data = prior, inherit.aes = FALSE,
             aes(x = mediana, y = nivel, size = ocupados),
             shape = 21, fill = NA, color = "black", stroke = 1.6) +
  geom_label(data = prior, inherit.aes = FALSE,
             aes(x = mediana, y = nivel,
                 label = paste0("Segmento prioritario:\n", sexo, " - ", nivel)),
             vjust = -1.4, fontface = "bold", color = "black",
             fill = "white", size = 3.8) +
  scale_color_manual(values = pal, name = NULL) +
  scale_size_area(max_size = 18, name = "Ocupados",
                  labels = label_number(scale = 1e-6, suffix = " M")) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = label_comma(prefix = "S/ "),
                     expand = expansion(mult = c(0.05, 0.15))) +
  labs(title = "Priorización: bajo ingreso y gran peso poblacional",
       subtitle = paste0("Tamaño = número de ocupados. Línea punteada = mediana global (S/ ",
                         comma(round(med_global)), ")"),
       x = "Ingreso mediano mensual", y = NULL, caption = cap)

# ------------------------------------------------------------
# 10. ANÁLISIS FINAL: regresión y retornos (%)
# ------------------------------------------------------------
modelo <- lm(log(ingreso) ~ nivel + sexo + edad, data = df, weights = peso)
summary(modelo)

ci <- confint(modelo)
coefs <- data.frame(term = names(coef(modelo)), est = coef(modelo),
                    lwr = ci[, 1], upr = ci[, 2]) |>
  filter(str_detect(term, "^nivel|^sexo")) |>
  mutate(etiqueta = str_replace(term, "^nivel", ""),
         etiqueta = ifelse(term == "sexoMujer", "Mujer (vs. hombre)", etiqueta),
         across(c(est, lwr, upr), ~ exp(.x) - 1),
         signo = ifelse(est >= 0, "Más ingreso", "Menos ingreso"))
g7 <- ggplot(coefs, aes(est, reorder(etiqueta, est), color = signo)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_pointrange(aes(xmin = lwr, xmax = upr), linewidth = 1.1, size = 0.8) +
  geom_text(aes(label = percent(est, accuracy = 1)), vjust = -1.2,
            size = 3.6, fontface = "bold", show.legend = FALSE) +
  scale_color_manual(values = c("Más ingreso" = "#14B8A6",
                                "Menos ingreso" = "#9B5DE5"), name = NULL) +
  scale_x_continuous(labels = percent) +
  labs(title = "¿Cuánto más (o menos) se gana? Efectos sobre el ingreso",
       subtitle = "Diferencia % del ingreso respecto a 'Hasta primaria' y a hombres, controlando por edad (IC 95%)",
       x = "Diferencia porcentual en el ingreso", y = NULL, caption = cap)

# ------------------------------------------------------------
# 11. GRÁFICOS ADICIONALES
# ------------------------------------------------------------

# --- GRÁFICO 8 (bivariado): brecha de género en % por nivel educativo
g8 <- ggplot(brecha, aes(brecha_mujer, nivel, fill = brecha_mujer)) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_col(width = 0.68) +
  geom_text(aes(label = percent(brecha_mujer, accuracy = 0.1)),
            hjust = -0.2, fontface = "bold", color = "grey20") +
  scale_fill_gradient(low = "#CDB4F6", high = "#6A1FD0", guide = "none") +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0.05, 0.18))) +
  labs(title = "¿En qué nivel educativo es mayor la brecha de género?",
       subtitle = "Cuánto menos gana (mediana) una mujer que un hombre del mismo nivel (ponderado)",
       x = "Brecha de ingreso mediano (mujer vs. hombre)", y = NULL, caption = cap)

# --- GRÁFICO 9 (bivariado): mapa de calor, educación x edad, por sexo
calor <- df |>
  group_by(nivel, grupo_edad, sexo) |>
  summarise(mediana = med_pond(ingreso, peso), n = n(), .groups = "drop") |>
  filter(n >= 10) |>                                  # evita celdas con muy pocos casos
  mutate(txt = ifelse(mediana > median(mediana), "claro", "oscuro"))

g9 <- ggplot(calor, aes(grupo_edad, nivel, fill = mediana)) +
  geom_tile(color = "white", linewidth = 1.2) +
  geom_text(aes(label = comma(round(mediana)), color = txt),
            size = 3.3, fontface = "bold") +
  facet_wrap(~ sexo) +
  scale_fill_gradientn(colours = c("#FFF3B0", "#7FE0C4", "#48CAE4", "#7B2FF7"),
                       labels = label_comma(prefix = "S/ "), name = "Ingreso mediano") +
  scale_color_manual(values = c("claro" = "white", "oscuro" = "grey15"), guide = "none") +
  scale_y_discrete(limits = rev) +
  labs(title = "El ingreso más alto combina educación superior y edad intermedia",
       subtitle = "Ingreso mediano mensual (S/) por nivel educativo y grupo de edad, según sexo (celdas con n < 10 omitidas)",
       x = "Grupo de edad", y = NULL, caption = cap) +
  theme(legend.key.width = unit(2.2, "cm"), panel.grid = element_blank())

# --- GRÁFICO 10 (bivariado): edad vs ingreso con línea de tendencia (como el de convergencia)
set.seed(123)
muestra <- df |> slice_sample(n = 4000, weight_by = peso)   # muestra representativa para graficar

g10 <- ggplot(muestra, aes(edad, ingreso, color = sexo, fill = sexo)) +
  geom_point(alpha = 0.22, size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, linewidth = 1.5,
              alpha = 0.18, linetype = "dashed") +
  scale_color_manual(values = pal, name = NULL) +
  scale_fill_manual(values = pal, guide = "none") +
  scale_y_log10(labels = label_comma(prefix = "S/ ")) +
  labs(title = "El ingreso sube hasta la mediana edad y luego se estanca",
       subtitle = "Edad vs. ingreso laboral mensual (escala log) con tendencia suavizada e IC, por sexo",
       x = "Edad (años)", y = "Ingreso laboral mensual", caption = cap)

# --- GRÁFICO 11 (multivariado): matriz de correlaciones y distribuciones
muestra_pairs <- muestra |>
  transmute(Log_ingreso = log(ingreso), Edad = edad,
            Nivel_educ = as.numeric(nivel), Sexo = sexo)

g11 <- ggpairs(muestra_pairs,
               columns = 1:3,
               mapping = aes(color = Sexo, fill = Sexo, alpha = 0.5),
               columnLabels = c("Log(ingreso)", "Edad", "Nivel educ. (1-6)"),
               upper = list(continuous = wrap("cor", size = 3.6)),
               lower = list(continuous = wrap("points", alpha = 0.18, size = 0.6)),
               diag  = list(continuous = wrap("densityDiag", alpha = 0.5)),
               title = "Relación entre ingreso, edad y educación (muestra de 4,000 ocupados)") +
  scale_color_manual(values = pal) +
  scale_fill_manual(values = pal)

# ------------------------------------------------------------
# 12. MOSTRAR Y GUARDAR
# ------------------------------------------------------------
g1; g2; g3; g4; g5; g6; g7; g8; g9; g10; g11

ggsave("g1_dist_ingreso.png", g1, width = 9, height = 5.5, dpi = 300)
ggsave("g2_ocupados_nivel.png", g2, width = 9, height = 5.5, dpi = 300)
ggsave("g3_boxplot_educ_sexo.png", g3, width = 10, height = 7, dpi = 300)
ggsave("g4_brecha_genero.png", g4, width = 10, height = 6.5, dpi = 300)
ggsave("g5_ingreso_edad.png", g5, width = 10, height = 6, dpi = 300)
ggsave("g6_priorizacion.png", g6, width = 10, height = 6.5, dpi = 300)
ggsave("g7_efectos_modelo.png", g7, width = 10, height = 6, dpi = 300)
ggsave("g8_brecha_porcentual.png", g8, width = 10, height = 6, dpi = 300)
ggsave("g9_mapa_calor.png", g9, width = 12, height = 6.5, dpi = 300)
ggsave("g10_edad_ingreso_tendencia.png", g10, width = 10, height = 6, dpi = 300)
ggsave("0.png", g11, width = 10, height = 8, dpi = 300)
# Tablas para la exposición
print(seg, n = 30)
print(brecha)
print(prior)
exp(coef(modelo)["sexoMujer"]) - 1   # brecha ajustada de las mujeres
summary(modelo)$r.squared            # qué tanto explica el modelo