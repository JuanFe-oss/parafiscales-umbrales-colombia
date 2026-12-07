library(tidyverse)
library(scales)
library(here)

s26 <- 1750905
res26 <- readRDS(here("output_temp", "res26_formales.rds"))

# ==============================================================================
# GRÁFICO 2: BARRAS POR TRAMO (CARTAGENA VS NACIONAL) CON N MUESTRAL
# ==============================================================================
n_nac <- nrow(res26)
n_ctg <- sum(res26$es_cartagena == 1)

df_g2 <- res26 %>%
  mutate(
    tramo = factor(
      case_when(
        w <= 2  ~ "Hasta 2 SMMLV\n(0% - Exonerado)",
        w <= 3  ~ ">2 a 3 SMMLV\n(Tarifa 6%)",
        w < 10  ~ ">3 y <10 SMMLV\n(Tarifa 13,5%)",   
        TRUE    ~ "10 SMMLV o más\n(Ya paga 13,5% hoy)"
      ),
      levels = c(
        "Hasta 2 SMMLV\n(0% - Exonerado)",
        ">2 a 3 SMMLV\n(Tarifa 6%)",
        ">3 y <10 SMMLV\n(Tarifa 13,5%)",
        "10 SMMLV o más\n(Ya paga 13,5% hoy)"
      )
    )
  )

g2_nac <- df_g2 %>%
  group_by(tramo) %>%
  summarise(trab = sum(fex), .groups = "drop") %>%
  mutate(Ambito = paste0("Nacional (n = ", format(n_nac, big.mark = ".", decimal.mark = ","), ")"),
         pct = 100 * trab / sum(trab))

g2_ctg <- df_g2 %>%
  filter(es_cartagena == 1) %>%
  group_by(tramo) %>%
  summarise(trab = sum(fex), .groups = "drop") %>%
  mutate(Ambito = paste0("Cartagena (n = ", format(n_ctg, big.mark = ".", decimal.mark = ","), ")"),
         pct = 100 * trab / sum(trab))

df_g2_plot <- bind_rows(g2_nac, g2_ctg)
pct_exento_nac <- g2_nac$pct[g2_nac$tramo == levels(df_g2$tramo)[1]]
pct_exento_ctg <- g2_ctg$pct[g2_ctg$tramo == levels(df_g2$tramo)[1]]
subt_g2 <- paste0(format(round(pct_exento_nac, 1), decimal.mark = ","), "% en el país y ",
                  format(round(pct_exento_ctg, 1), decimal.mark = ","), "% en Cartagena gana hasta 2 SMMLV ($3,50M) y mantiene exoneración")

g2 <- ggplot(df_g2_plot, aes(x = tramo, y = pct, fill = Ambito)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62) +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            position = position_dodge(width = 0.72), vjust = -0.45, size = 3.8, fontface = "bold") +
  scale_fill_manual(values = c("#1B4F72", "#2E86C1")) +
  scale_y_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Distribución de asalariados formales privados según tramos del Art. 20 (2026)",
    subtitle = subt_g2,
    x = NULL,
    y = "Participación en asalariados formales (%)",
    fill = NULL,
    caption = "Fuente: Cálculos propios con microdatos GEIH - DANE (Ene-Ago 2026). Ponderado con factores de expansión."
  ) +
  theme_minimal(base_size = 11.5) +
  theme(legend.position = "top")

ggsave(here("output_plots", "grafico2_distribucion_geih.png"), g2, width = 8.8, height = 5, dpi = 300)

# ==============================================================================
# GRÁFICO 3 : DOBLE TRAMPA (2 SMMLV Y 3 SMMLV) EN APORTES ADICIONALES
# ==============================================================================
# Tramo 2 SMMLV: pasa de 0% en w=2 a 6% sobre todo w.
# Costo adicional = 0.06 * w * s26; Aumento = (w - 2) * s26.
# Ratio >= 100% hasta w = 2 / 0.94 = 2.128 SMMLV ($3,73M).
tramo_2 <- tibble(
  panel = "Salto en 2 SMMLV ($3,50M → Tarifa pasa de 0% a 6%)",
  w = seq(2.01, 2.45, by = 0.002),
  ratio = 100 * (0.06 * w) / (w - 2),
  limite = 2 / 0.94
)

# Tramo 3 SMMLV: pasa de 6% en w=3 (costo 0.18*s26) a 13.5% sobre todo w.
# Costo adicional = (0.135*w - 0.18)*s26; Aumento = (w - 3)*s26.
# Ratio >= 100% hasta w = (3 - 0.18) / (1 - 0.135) = 3.260 SMMLV ($5,71M).
tramo_3 <- tibble(
  panel = "Salto en 3 SMMLV ($5,25M → Tarifa pasa de 6% a 13,5%)",
  w = seq(3.01, 3.55, by = 0.002),
  ratio = 100 * (0.135 * w - 0.18) / (w - 3),
  limite = (3 - 0.18) / (1 - 0.135)
)

df_g3 <- bind_rows(tramo_2, tramo_3)

anotaciones_g3 <- tibble(
  panel = c(
    "Salto en 2 SMMLV ($3,50M → Tarifa pasa de 0% a 6%)",
    "Salto en 3 SMMLV ($5,25M → Tarifa pasa de 6% a 13,5%)"
  ),
  x_text = c(2.14, 3.275),
  y_text = c(260, 260),
  etiqueta = c(
    "← 2,00 a 2,13 SMMLV ($3,50M–$3,73M):\nEl costo adicional de aportes para el\nempleador supera el 100% del aumento",
    "← 3,00 a 3,26 SMMLV ($5,25M–$5,71M):\nZona más ancha donde el sobrecosto\nde aportes supera el aumento salarial"
  )
)

g3 <- ggplot(df_g3, aes(x = w, y = ratio)) +
  geom_area(data = filter(df_g3, w <= limite), fill = "#E74C3C", alpha = 0.22) +
  geom_line(linewidth = 1.2, color = "#C0392B") +
  geom_hline(yintercept = 100, linetype = "dashed", color = "#2C3E50", linewidth = 0.9) +
  geom_vline(aes(xintercept = limite), linetype = "dotted", color = "#C0392B", linewidth = 0.9) +
  geom_text(data = anotaciones_g3, aes(x = x_text, y = y_text, label = etiqueta),
            hjust = 0, color = "#922B21", fontface = "bold", size = 3.2) +
  facet_wrap(~panel, scales = "free_x", ncol = 2) +
  scale_y_continuous(limits = c(0, 380), labels = function(x) paste0(x, "%")) +
  labs(
    title = "La trampa de los escalones: Aportes adicionales como % del aumento salarial",
    subtitle = "En las zonas sombreadas, subir el sueldo cuesta más en aportes patronales que el incremento mismo sobre el umbral",
    x = "Nuevo salario ofrecido (en SMMLV 2026)",
    y = "Aportes adicionales / Aumento sobre umbral (%)",
    caption = "Fuente: Cálculos propios con base en Art. 20 del PL 477 de 2026 (Salud, SENA e ICBF a cargo del empleador)."
  ) +
  theme_minimal(base_size = 11) +
  theme(strip.text = element_text(face = "bold", size = 10))

ggsave(here("output_plots", "grafico3_trampa_aumentos.png"), g3, width = 11.2, height = 5, dpi = 300)

# ==============================================================================
# GRÁFICO 4: APORTES ADICIONALES ANUALES Y TRADE-OFF RECAUDATORIO
# ==============================================================================
tau_ponencia <- 0.135  # NUEVO v3: supuesto, ver comentario en costo_ponencia
df_g4_base <- res26 %>%
  filter(w < 10) %>%  # CORRECCIÓN v2: < 10 SMMLV
  mutate(
    tamano_label = factor(
      case_when(
        as.numeric(p3069) %in% c(1, 2, 3)    ~ "Microempresa*\n(1-5 trab.)",
        as.numeric(p3069) %in% c(4, 5, 6, 7) ~ "Pyme\n(6-50 trab.)",
        as.numeric(p3069) %in% c(8, 9, 10)   ~ "Gran empresa\n(51+ trab.)"
      ),
      levels = c("Microempresa*\n(1-5 trab.)", "Pyme\n(6-50 trab.)", "Gran empresa\n(51+ trab.)")
    ),
    costo_pleno = case_when(w <= 2 ~ 0, w <= 3 ~ 0.06 * salario_mensual, TRUE ~ 0.135 * salario_mensual),
    costo_marginal = case_when(w <= 2 ~ 0, w <= 3 ~ 0.06 * (salario_mensual - 2 * s26), TRUE ~ 0.06 * s26 + 0.135 * (salario_mensual - 3 * s26)),
    costo_ponencia = ifelse(w > 3, tau_ponencia * (salario_mensual - 3 * s26), 0)
  )

# Tabla 3 con porcentajes calculados sin redondeo previo
tabla3 <- df_g4_base %>%
  filter(!is.na(tamano_label)) %>%
  group_by(tamano_label) %>%
  summarise(pleno_B = sum(costo_pleno * 12 * fex) / 1e12,
            marginal_B = sum(costo_marginal * 12 * fex) / 1e12,
            ponencia_B = sum(costo_ponencia * 12 * fex) / 1e12, .groups = "drop") %>%
  bind_rows(summarise(., tamano_label = "Total", pleno_B = sum(pleno_B), marginal_B = sum(marginal_B),
                      ponencia_B = sum(ponencia_B))) %>%
  mutate(diferencia_B = marginal_B - pleno_B, reduccion_pct = 100 * diferencia_B / pleno_B,
         ponencia_pct_de_pleno = 100 * ponencia_B / pleno_B)  
print(tabla3)
dir.create(here("output_tablas"), showWarnings = FALSE)
write_csv(tabla3, here("output_tablas", "tabla3_pleno_vs_marginal.csv"))

tot_pleno <- tabla3$pleno_B[tabla3$tamano_label == "Total"]
tot_marg  <- tabla3$marginal_B[tabla3$tamano_label == "Total"]
fmt_b <- function(v) format(round(v, 2), nsmall = 2, decimal.mark = ",")
lab_pleno <- paste0("Tarifa Plena Art. 20 ($", fmt_b(tot_pleno), " B)")
lab_marg  <- paste0("Tarifa Marginal sin saltos ($", fmt_b(tot_marg), " B)")
subt_g4 <- paste0("Sobrecosto de nómina en asalariados entre >2 y <10 SMMLV. Corregir los saltos reduce el recaudo en ",
                  round(100 * (1 - tot_marg / tot_pleno)), "% ($", fmt_b(tot_pleno - tot_marg), " B menos)")

df_g4 <- df_g4_base %>%
  filter(!is.na(tamano_label)) %>%
  group_by(tamano_label) %>%
  summarise(
    pleno    = sum(costo_pleno * 12 * fex) / 1e12,
    marginal = sum(costo_marginal * 12 * fex) / 1e12,
    .groups = "drop"
  ) %>%
  rename(!!lab_pleno := pleno, !!lab_marg := marginal) %>%
  pivot_longer(cols = -tamano_label, names_to = "Escenario", values_to = "Billones")

g4 <- ggplot(df_g4, aes(x = tamano_label, y = Billones, fill = Escenario)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = paste0("$", format(round(Billones, 2), nsmall = 2, decimal.mark = ","), " B")),
            position = position_dodge(width = 0.7), vjust = -0.4, size = 3.8, fontface = "bold") +
  scale_fill_manual(values = setNames(c("#C0392B", "#2E86C1"), c(lab_pleno, lab_marg))) +
  scale_y_continuous(limits = c(0, max(df_g4$Billones) * 1.18), labels = function(x) paste0("$", x, " B")) +
  labs(
    title = "Aportes adicionales anuales por tamaño de empresa: Art. 20 vs. Diseño Marginal",
    subtitle = subt_g4,
    x = NULL,
    y = "Aportes adicionales anuales (Billones COP)",
    fill = NULL,
    caption = "Fuente: Cálculos propios con microdatos GEIH - DANE (Ene-Ago 2026). *Cifra de microempresa es un techo: la GEIH no distingue\npersonas naturales (exoneradas según número de empleados en Art. 114-1 E.T.) de personas jurídicas."
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top")

ggsave(here("output_plots", "grafico4_costo_tamano_empresa.png"), g4, width = 9.2, height = 5.3, dpi = 300)