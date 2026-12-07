library(tidyverse)
library(scales)
library(here)

set.seed(2026)

res26 <- readRDS(here("output_temp", "res26_formales.rds"))
s26 <- 1750905
dir.create(here("output_tablas"), showWarnings = FALSE)  # CORRECCIÓN v2: no depender del script 02

# 1. Base neta con códigos completos de p3069 (1 a 10)
base_neta <- res26 %>%
  filter(w < 10) %>%  
  mutate(
    tamano_firma = case_when(
      as.numeric(p3069) %in% c(1, 2, 3)     ~ "1. Microempresa (1-5 trab.)",
      as.numeric(p3069) %in% c(4, 5, 6, 7)  ~ "2. Pyme (6-50 trab.)",
      as.numeric(p3069) %in% c(8, 9, 10)    ~ "3. Gran empresa (51+ trab.)",
      TRUE ~ "4. No informa"
    ),
    costo_mes_pleno = case_when(
      w <= 2 ~ 0,
      w <= 3 ~ 0.06 * salario_mensual,
      TRUE   ~ 0.135 * salario_mensual
    ),
    costo_mes_marginal = case_when(
      w <= 2 ~ 0,
      w <= 3 ~ 0.06 * (salario_mensual - 2 * s26),
      TRUE   ~ 0.06 * (1 * s26) + 0.135 * (salario_mensual - 3 * s26)
    ),
    pct_aumento_costo = costo_mes_pleno / (salario_mensual * 1.35)
  )

# 2. Tabla 4 
tabla_tamano <- function(df, ambito_nombre) {
  df %>%
    group_by(tamano_firma) %>%
    summarise(
      trabajadores_tot = round(sum(fex)),
      afectados_gt2    = round(sum(fex[w > 2])),
      pct_afectados    = round(100 * afectados_gt2 / trabajadores_tot, 2),
      recaudo_pleno_MM = round(sum(costo_mes_pleno * 12 * fex) / 1e6, 1),
      .groups = "drop"
    ) %>%
    mutate(
      ambito = ambito_nombre,
      share_recaudo_pct = round(100 * recaudo_pleno_MM / sum(recaudo_pleno_MM), 2),
      .before = 1
    )
}

res_tamano <- bind_rows(
  tabla_tamano(base_neta, "Nacional"),
  tabla_tamano(filter(base_neta, es_cartagena == 1), "Cartagena")
)

print("=== TABLA 4 CORREGIDA: INCIDENCIA POR TAMAÑO DE EMPRESA ===")
print(res_tamano, width = Inf)
write_csv(res_tamano, here("output_tablas", "tabla4_incidencia_tamano_firma.csv"))

# 3. Tabla 5: Simulación Monte Carlo de empleos en riesgo (1.000 iteraciones)
correr_montecarlo <- function(df, ambito_nombre, n_sim = 1000) {
  no_inf <- sum(df$fex[df$tamano_firma == "4. No informa"]) / sum(df$fex)
  message(ambito_nombre, ": trabajadores sin tamaño de empresa (excluidos de la simulación) = ", round(100 * no_inf, 2), "%")
  choque_grupos <- df %>%
    group_by(tamano_firma) %>%
    summarise(masa_choque = sum(fex * pct_aumento_costo), .groups = "drop")
  
  masa_pyme <- choque_grupos %>%
    filter(tamano_firma %in% c("1. Microempresa (1-5 trab.)", "2. Pyme (6-50 trab.)")) %>%
    summarise(s = sum(masa_choque)) %>% pull(s)
  
  masa_gran <- choque_grupos %>%
    filter(tamano_firma == "3. Gran empresa (51+ trab.)") %>%
    summarise(s = sum(masa_choque)) %>% pull(s)
  
  sims <- replicate(n_sim, {
    e_pyme <- runif(1, min = 0.20, max = 0.45)
    e_gran <- runif(1, min = 0.10, max = 0.30)
    (masa_pyme * e_pyme) + (masa_gran * e_gran)
  })
  
  # NUEVO v3 (sensibilidad): rangos de elasticidad escalados por k (0,5 = 50 % menores; 1,5 = 50 % mayores).
  # Como DeltaL es lineal en las elasticidades, escalar los rangos equivale a multiplicar cada
  # iteración por k con los mismos números aleatorios: el escenario base (k = 1) no cambia.
  map_dfr(c(1, 0.5, 1.5), function(k) tibble(
    ambito = ambito_nombre,
    factor_elasticidad = k,
    empleos_riesgo_media = round(mean(k * sims)),
    is_95_inferior       = round(quantile(k * sims, 0.025)),
    is_95_superior       = round(quantile(k * sims, 0.975))
  ))
}

res_mc_todo <- bind_rows(
  correr_montecarlo(base_neta, "Nacional"),
  correr_montecarlo(filter(base_neta, es_cartagena == 1), "Cartagena")
)
res_mc <- res_mc_todo %>% filter(factor_elasticidad == 1) %>% select(-factor_elasticidad)
print("=== SENSIBILIDAD: ELASTICIDADES 50 % MENORES (0.5) Y 50 % MAYORES (1.5) ===")
print(res_mc_todo, width = Inf)
write_csv(res_mc_todo, here("output_tablas", "tabla5b_sensibilidad_elasticidad.csv"))

print("=== TABLA 5: SIMULACIÓN MONTE CARLO DE EMPLEOS EN RIESGO (IC 95%) ===")
print(res_mc, width = Inf)
write_csv(res_mc, here("output_tablas", "tabla5_montecarlo_empleo.csv"))


