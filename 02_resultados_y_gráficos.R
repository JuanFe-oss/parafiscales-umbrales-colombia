library(tidyverse)
library(scales)
library(here)

# 1. Cargar las bases limpias que acabas de guardar
res25 <- readRDS(here("output_temp", "res25_formales.rds"))
res26 <- readRDS(here("output_temp", "res26_formales.rds"))

# 2. Parámetros oficiales y saltos mecánicos (SMMLV 2026 = $1.750.905)
s26 <- 1750905
salto_2 <- 0.06 * (2 * s26)            # $210.109 / mes
salto_3 <- (0.135 - 0.06) * (3 * s26)  # $393.954 / mes adicionales

cat("Salto mensual al cruzar 2 SMMLV:", dollar(salto_2), "\n")
cat("Salto mensual al cruzar 3 SMMLV:", dollar(salto_3), "\n\n")

# 3. Función para clasificar tramos del Art. 20 y resumir
resumen_tramos <- function(df, anio_label) {
  df_tramos <- df %>%
    mutate(
      tramo = case_when(
        # se separa a quienes ganan 10 SMMLV o más. Ya cotizan la tarifa plena
        # (art. 114-1 E.T. solo exonera salarios < 10 SMMLV), así que el art. 20 no los afecta.
        w <= 2 ~ "1. Hasta 2 SMMLV (0% - Exonerado)",
        w <= 3 ~ "2. Más de 2 a 3 SMMLV (6%)",
        w < 10 ~ "3. Más de 3 y menos de 10 SMMLV (13,5%)",
        TRUE   ~ "4. 10 SMMLV o más (ya cotiza hoy, no afectado)"
      )
    )
  
  nac <- df_tramos %>%
    group_by(tramo) %>%
    summarise(trabajadores = round(sum(fex)), .groups = "drop") %>%
    mutate(pct_nacional = round(100 * trabajadores / sum(trabajadores), 2))
  
  ctg <- df_tramos %>%
    filter(es_cartagena == 1) %>%
    group_by(tramo) %>%
    summarise(trab_ctg = round(sum(fex)), .groups = "drop") %>%
    mutate(pct_cartagena = round(100 * trab_ctg / sum(trab_ctg), 2))
  
  left_join(nac, ctg, by = "tramo") %>%
    mutate(anio = anio_label, .before = 1)
}

tabla_2025 <- resumen_tramos(res25, "2025 (Todo el año)")
tabla_2026 <- resumen_tramos(res26, "2026 (Ene-Ago)")

print("=== TABLA 1: PARTICIPACIÓN POR TRAMO (NACIONAL VS CARTAGENA) ===")
bind_rows(tabla_2025, tabla_2026) %>% print(n = 10)

# 4. Función para medir la "Zona de Salto" (+- 0.2 SMMLV alrededor de los umbrales)
resumen_zona_salto <- function(df, anio_label, ambito_label) {
  df %>%
    summarise(
      anio = anio_label,
      ambito = ambito_label,
      cerca_2_smmlv_pct = round(100 * sum(fex[w > 1.8 & w <= 2.2]) / sum(fex), 2),
      cerca_3_smmlv_pct = round(100 * sum(fex[w > 2.8 & w <= 3.2]) / sum(fex), 2),
      total_zona_salto_pct = round(100 * sum(fex[(w > 1.8 & w <= 2.2) | (w > 2.8 & w <= 3.2)]) / sum(fex), 2),
      mayor_2_smmlv_pct = round(100 * sum(fex[w > 2]) / sum(fex), 2),
      # afectados reales = más de 2 y menos de 10 SMMLV
      afectados_reales_pct = round(100 * sum(fex[w > 2 & w < 10]) / sum(fex), 2)
    )
}

print("=== TABLA 2: ZONA DE SALTO (+-0.2 SMMLV) ===")
tabla_zonas <- bind_rows(
  resumen_zona_salto(res25, "2025", "Nacional"),
  resumen_zona_salto(filter(res25, es_cartagena == 1), "2025", "Cartagena"),
  resumen_zona_salto(res26, "2026 (Ene-Ago)", "Nacional"),
  resumen_zona_salto(filter(res26, es_cartagena == 1), "2026 (Ene-Ago)", "Cartagena")
)
print(tabla_zonas)

# 5. Guardar tablas agregadas 
dir.create(here("output_tablas"), showWarnings = FALSE)
write_csv(bind_rows(tabla_2025, tabla_2026), here("output_tablas", "tabla1_tramos_art20.csv"))
write_csv(tabla_zonas, here("output_tablas", "tabla2_zona_salto.csv"))

# 6. Gráfico 1: Escalón mecánico de tarifa adicional
curva <- tibble(w = seq(1, 5, by = 0.001)) %>%
  mutate(tasa = case_when(w <= 2 ~ 0, w <= 3 ~ 0.06, TRUE ~ 0.135))

g1 <- ggplot(curva, aes(w, 100 * tasa)) +
  geom_step(linewidth = 1.2, color = "#1B4F72") +
  annotate("text", x = 2.05, y = 7.2, label = "Salto en 2 SMMLV:\n+$210.109 / mes", hjust = 0, size = 3.8, fontface = "bold", color = "#C0392B") +
  annotate("text", x = 3.05, y = 14.8, label = "Salto en 3 SMMLV:\n+$393.954 / mes", hjust = 0, size = 3.8, fontface = "bold", color = "#C0392B") +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 16)) +
  labs(
    title = "Art. 20 Ley de Rescate: Tarifa adicional sobre el salario total",
    subtitle = "Aportes a Salud, SENA e ICBF a cargo del empleador (hoy exonerados hasta 10 SMMLV)",
    x = "Salario del trabajador (en SMMLV)",
    y = "Aportes adicionales (% del salario total)",
    caption = "Fuente: Cálculos propios con base en PL 477 de 2026 (Escenario base: tarifa plena sobre todo el salario)."
  ) +
  theme_minimal(base_size = 12)

# 7. Gráfico 2: Distribución salarial en 2026 (Nacional vs Cartagena)
g2 <- res26 %>%
  filter(w < 6) %>%
  mutate(grupo = ifelse(es_cartagena == 1, "Cartagena", "Nacional")) %>%
  ggplot(aes(w, weight = fex)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 0.1, fill = "#2E86C1", color = "white", alpha = 0.85) +
  geom_vline(xintercept = c(2, 3), linetype = "dashed", color = "#C0392B", linewidth = 0.9) +
  facet_wrap(~grupo, ncol = 1) +
  labs(
    title = "Distribución de asalariados formales privados y umbrales del Art. 20 (2026)",
    subtitle = "Líneas rojas marcan los saltos de 2 SMMLV ($3,50M) y 3 SMMLV ($5,25M)",
    x = "Salario mensual (SMMLV 2026)",
    y = "Densidad de trabajadores formales",
    caption = "Fuente: Cálculos propios con microdatos GEIH - DANE (Ene-Ago 2026)."
  ) +
  theme_minimal(base_size = 12)

dir.create(here("output_plots"), showWarnings = FALSE)
ggsave(here("output_plots", "grafico1_escalon_art20.png"), g1, width = 8.5, height = 4.8, dpi = 300)
# el histograma se guarda con otro nombre; antes lo sobrescribía el Gráfico 2 de 04_plots.R
ggsave(here("output_plots", "grafico2b_histograma_geih.png"), g2, width = 8.5, height = 6, dpi = 300)