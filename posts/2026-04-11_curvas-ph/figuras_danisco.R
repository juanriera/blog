# Figuras del artículo «Modelizar la curva de acidificación del queso».
# Tres modelos: logístico, Gompertz y Richards.
# Los datos y los parámetros ajustados se leen del repositorio queso-biorreactor,
# donde se guarda la única copia (el ajuste está en scripts/ajuste_3modelos.R).
# Ejecutar desde la carpeta del artículo: las figuras se guardan en imagenes/.

library(dplyr)
library(readr)
library(ggplot2)
library(patchwork)

T_MAX   <- 14
url_qb  <- "https://raw.githubusercontent.com/juanriera/queso-biorreactor/main/datos/"
latin1  <- locale(encoding = "ISO-8859-1", decimal_mark = ",", grouping_mark = ".")
modelos <- c("Gompertz", "Logistica", "Richards")
etiq_modelo <- c(Gompertz = "Gompertz", Logistica = "Logística", Richards = "Richards")
coma <- function(x) format(x, decimal.mark = ",", trim = TRUE)

datos <- read_csv2(paste0(url_qb, "curvas-pH-Danisco.csv"),
                   locale = latin1, show_col_types = FALSE) |>
  mutate(temperatura = factor(temperatura))

parametros <- read_csv2(paste0(url_qb, "comparacion_3modelos.csv"),
                        locale = latin1, show_col_types = FALSE) |>
  mutate(temperatura = factor(temperatura),
         modelo = factor(modelo, levels = modelos))

colores_temp <- c("25" = "#E63946", "32" = "#457B9D", "37" = "#2D6A4F", "40" = "#9B5DE5")
nombre_cepa  <- c(MA = "MA11", TA050 = "TA050")

tema <- theme_bw(base_size = 11) +
  theme(legend.position = "right", panel.grid.minor = element_blank())

# ── Curvas originales ─────────────────────────────────────────────────────────
curvas <- function(sel) {
  ggplot(filter(datos, cepa == sel), aes(hora, pH, color = temperatura)) +
    geom_line(linewidth = 1) +
    scale_color_manual(values = colores_temp, name = "T (°C)") +
    scale_x_continuous(breaks = seq(0, 24, 2)) +
    scale_y_continuous(breaks = seq(4, 7, 0.2), limits = c(4, 7), labels = coma) +
    labs(title = paste("Cepa", nombre_cepa[[sel]]), x = "Tiempo (horas)", y = "pH") +
    tema
}
ggsave("imagenes/04-danisco-curvas-raw.png", curvas("MA") + curvas("TA050"),
       width = 12, height = 5, dpi = 150)

# ── Ajuste de los tres modelos, con los parámetros de la tabla ────────────────
predicho <- parametros |>
  group_by(cepa, temperatura, modelo) |>
  reframe(hora = seq(0, T_MAX, by = 0.05),
          z    = exp(r * (hora - t0)),
          pH   = K + (A - K) * case_when(
            modelo == "Gompertz"  ~ exp(-z),
            modelo == "Logistica" ~ 1 / (1 + z),
            modelo == "Richards"  ~ (1 + nu * z)^(-1 / nu)))

ajuste <- function(sel) {
  ggplot(mapping = aes(hora, pH, color = temperatura)) +
    geom_point(data = filter(datos, cepa == sel, hora <= T_MAX), size = 1.5, alpha = 0.5) +
    geom_line(data = filter(predicho, cepa == sel), aes(linetype = modelo), linewidth = 0.8) +
    scale_color_manual(values = colores_temp, name = "T (°C)") +
    scale_linetype_manual(values = c(Gompertz = "dashed", Logistica = "dotted", Richards = "solid"),
                          labels = etiq_modelo, name = "Modelo") +
    scale_x_continuous(breaks = seq(0, T_MAX, 2)) +
    scale_y_continuous(breaks = seq(4, 7, 0.2), limits = c(4, 7), labels = coma) +
    labs(title = paste0("Cepa ", nombre_cepa[[sel]], ": ajuste de Gompertz, logística y Richards"),
         subtitle = paste("Datos limitados a t ≤", T_MAX, "h"),
         x = "Tiempo (horas)", y = "pH") +
    tema
}
ggsave("imagenes/06-danisco-fig-ajuste-MA.png",    ajuste("MA"),    width = 9, height = 5.5, dpi = 150)
ggsave("imagenes/06-danisco-fig-ajuste-TA050.png", ajuste("TA050"), width = 9, height = 5.5, dpi = 150)

# ── AIC por cepa y temperatura ────────────────────────────────────────────────
p_aic <- parametros |>
  mutate(cepa = nombre_cepa[cepa], temperatura = paste(temperatura, "°C")) |>
  ggplot(aes(modelo, AIC, fill = modelo)) +
  geom_col(alpha = 0.85, width = 0.6) +
  geom_text(aes(label = round(AIC)), vjust = 1.4, size = 3) +
  facet_grid(cepa ~ temperatura) +
  scale_x_discrete(labels = etiq_modelo) +
  scale_y_continuous(limits = c(-430, 0)) +
  scale_fill_manual(values = c(Gompertz = "#2E75B6", Logistica = "#C00000", Richards = "#70AD47"),
                    labels = etiq_modelo) +
  labs(title = "Comparación de modelos: AIC por cepa y temperatura",
       subtitle = paste0("Datos limitados a t ≤ ", T_MAX, " h. Un AIC menor indica un ajuste mejor"),
       x = NULL, y = "AIC", fill = NULL) +
  tema +
  theme(legend.position = "bottom", panel.grid.major.x = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("imagenes/comparacion_modelos.png", p_aic, width = 9, height = 6, dpi = 150)

# ── Richards: mismo ν, distinta temperatura (curvas simuladas) ────────────────
A <- 6.8; K <- 5.2; nu <- 0.5
sim <- tibble(caso = c("Mayor temperatura", "Condiciones estándar"), r = c(0.65, 0.45), ti = c(7, 10)) |>
  mutate(vmax = r * (A - K) * (1 + nu)^(-1 / nu - 1), phi = K + (A - K) * (1 + nu)^(-1 / nu),
         etiqueta = paste0(caso, "\nti = ", ti, " h; Vmax = ", coma(round(vmax, 3)), " pH/h"))
linea <- sim |> group_by(caso, r, ti) |>
  reframe(hora = seq(0, 20, 0.05), pH = K + (A - K) * (1 + nu * exp(r * (hora - ti)))^(-1 / nu))
col_sim <- c("Mayor temperatura" = "#C00000", "Condiciones estándar" = "#2E75B6")
p_nu <- ggplot(linea, aes(hora, pH, color = caso)) +
  geom_hline(yintercept = c(A, K), linetype = "dotted", color = "grey50") +
  geom_hline(yintercept = sim$phi[1], linetype = "dotted", color = "grey70") +
  geom_line(linewidth = 1) +
  geom_segment(data = sim, aes(x = ti, xend = ti, y = 5.15, yend = phi), linetype = "dotted") +
  geom_point(data = sim, aes(ti, phi), shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_text(data = sim, aes(x = c(0.3, 10.5), y = c(6.2, 6.4), label = etiqueta), hjust = 0, size = 3.3) +
  annotate("text", x = 20, y = sim$phi[1] + 0.05, label = "55,6 % completado", hjust = 1, size = 3, color = "grey50") +
  scale_color_manual(values = col_sim, guide = "none") +
  scale_x_continuous(breaks = seq(0, 20, 2)) +
  scale_y_continuous(breaks = seq(5, 7, 0.2), limits = c(5, 7), labels = coma) +
  labs(title = "Modelo de Richards: mismo ν (0,5), distinta temperatura",
       x = "Tiempo (horas)", y = "pH") +
  tema
ggsave("imagenes/07-richards-nu-proceso.png", p_nu, width = 9, height = 5.5, dpi = 150)

# ── Logística: efecto de la dosis como desplazamiento en el tiempo ────────────
# Mietton et al. (1994): con siembras de 5e6 a 5e7 células/ml, duplicar la dosis
# adelanta la curva un tiempo de generación (tg), sin cambiar la pendiente.
r <- 0.75; tg <- 1; ti_ref <- 6
dosis <- tibble(dosis = factor(c("X/2", "X", "2X"), levels = c("X/2", "X", "2X")),
                ti = ti_ref + c(tg, 0, -tg))
curvas_dosis <- dosis |> group_by(dosis, ti) |>
  reframe(hora = seq(0, 14, 0.05), pH = K + (A - K) / (1 + exp(r * (hora - ti))))
flechas <- tibble(ti = c(5, 6)) |> mutate(x = ti + log((A - K) / (5.6 - K) - 1) / r, xend = x + tg)
p_dosis <- ggplot(curvas_dosis, aes(hora, pH, color = dosis)) +
  geom_hline(yintercept = c(A, K), linetype = "dotted", color = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(data = dosis, aes(ti, K + (A - K) / 2), shape = 21, fill = "white", size = 3, stroke = 1.2) +
  geom_segment(data = flechas, aes(x = x, xend = xend, y = 5.6, yend = 5.6), inherit.aes = FALSE,
               arrow = arrow(ends = "both", length = unit(1.8, "mm")), color = "grey20") +
  geom_text(data = flechas, aes((x + xend) / 2, 5.65), label = "tg", inherit.aes = FALSE, size = 3.3) +
  annotate("text", x = 14, y = 6.1, hjust = 1, size = 3.3, color = "grey30",
           label = paste("Misma Vmax en las tres curvas:", format(r * (A - K) / 4, nsmall = 2, decimal.mark = ","), "pH/h")) +
  scale_color_manual(values = c("X/2" = "#C00000", "X" = "grey30", "2X" = "#2E75B6"), name = "Dosis") +
  scale_x_continuous(breaks = seq(0, 14, 2)) +
  scale_y_continuous(breaks = seq(5, 7, 0.2), limits = c(5, 7), labels = coma) +
  labs(title = "Modelo logístico: efecto de la dosis de fermento", x = "Tiempo (horas)", y = "pH") +
  tema
ggsave("imagenes/10-dosis-logistica.png", p_dosis, width = 9, height = 5.5, dpi = 150)
