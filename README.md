# Umbrales en la exoneración de aportes parafiscales: efectos fiscales y sobre el empleo en Colombia


---

## 1. ¿De qué trata?

El artículo 20 del Proyecto de Ley 477 de 2026 propone que la exoneración de los aportes patronales a salud, SENA e ICBF dependa de umbrales salariales (2 y 3 SMMLV). En ese diseño, la **tarifa plena** se cobra sobre todo el salario cuando el trabajador supera el umbral. Eso crea **saltos discretos (*notches*)**: un aumento salarial pequeño justo por encima del umbral puede costarle a la empresa más en aportes de lo que le cuesta el aumento mismo. Así se forman "trampas salariales" que desincentivan los aumentos y la formalización.

Este repositorio cuantifica ese efecto con microdatos de la GEIH, a nivel **nacional** y para **Cartagena**, y compara tres diseños:

| Escenario | Descripción |
|---|---|
| **Tarifa plena** (texto radicado) | La tarifa se aplica sobre todo el salario una vez se supera el umbral. |
| **Esquema marginal** (alternativa propuesta) | La tarifa se aplica solo sobre el excedente del umbral, así que no hay saltos. |
| **Primer debate** | Exoneración hasta 3 SMMLV y aportes sobre el excedente (tarifa supuesta de 13,5 % mientras no haya tarifas oficiales). |

### Preguntas que responde
1. ¿Cuántos asalariados formales están en cada tramo salarial y cuántos se concentran alrededor de los umbrales?
2. ¿En qué rangos salariales un aumento cuesta más en aportes que el propio aumento?
3. ¿Cuánto se recauda con cada diseño y cómo se reparte el costo entre micro, pequeñas, medianas y grandes empresas?
4. ¿Cuál es el efecto estimado sobre el empleo formal y qué tan sensible es a la elasticidad supuesta?

---

## 2. Datos

**Fuente:** Gran Encuesta Integrada de Hogares (GEIH), DANE, en formato Stata (`.dta`).
- 2025: año completo (SMMLV = $1.423.500).
- 2026: enero a agosto (SMMLV = $1.750.905).
- Módulos que se usan: *Características generales* y *Ocupados*.

Los microdatos **no se incluyen** en el repositorio por su tamaño y porque los distribuye el DANE. Se descargan en el [Archivo Nacional de Datos del DANE](https://microdatos.dane.gov.co/).

**Población de análisis:** asalariados formales del sector privado con salario menor a 10 SMMLV, ponderados con el factor de expansión (`fex`).

### Estructura esperada de carpetas
```
proyecto/
├── Data_2025/        # .dta mensuales de la GEIH 2025 (pueden estar en subcarpetas)
├── Data_2026/        # .dta mensuales de la GEIH 2026
├── scripts/          # este repositorio
├── output_temp/      # se crea automáticamente
├── output_tablas/    # se crea automáticamente
└── output_plots/     # se crea automáticamente
```
Las rutas se resuelven con el paquete `here`, a partir de la raíz del proyecto (donde está el `.Rproj` o la carpeta `.here`). El script 01 busca los archivos en `Data_2025/` y `Data_2026/` por el nombre del módulo ("Caracter", "Ocupados").

---

## 3. Orden de ejecución

Los scripts deben correrse **en orden**, porque cada uno usa lo que genera el anterior.

| # | Script | Qué hace | Salidas |
|---|---|---|---|
| 01 | `01_Import_and_Cleaning.R` | Importa y une los módulos de la GEIH, filtra asalariados formales privados, calcula el salario en SMMLV (`w`) e identifica Cartagena. | `output_temp/res25_formales.rds`, `res26_formales.rds` |
| 02 | `02_resultados_y_gráficos.R` | Distribución por tramos del art. 20 y concentración en la "zona de salto" (±0,2 SMMLV alrededor de 2 y 3). | Tabla 1, Tabla 2, Figura 1 |
| 03 | `03_simulation.R` | Incidencia del sobrecosto por tamaño de empresa y simulación de Monte Carlo (1.000 réplicas, semilla 2026) del efecto en el empleo, con sensibilidad de la elasticidad (×0,5, ×1, ×1,5). | Tabla 4, Tabla 5, Tabla 6 |
| 04 | `04_plots.R` | Distribución salarial, trampa de aumentos, recaudo con tarifa plena, marginal y primer debate, y costo por tamaño de empresa. | Tabla 3, Figuras 2, 3 y 4 |


### Correspondencia con el artículo
| Artículo | Archivo |
|---|---|
| Tabla 1. Distribución por tramos del art. 20 | `output_tablas/tabla1_tramos_art20.csv` |
| Tabla 2. Concentración alrededor de los umbrales | `output_tablas/tabla2_zona_salto.csv` |
| Tabla 3. Recaudo: tarifa plena, marginal y primer debate | `output_tablas/tabla3_pleno_vs_marginal.csv` |
| Tabla 4. Incidencia por tamaño de empresa | `output_tablas/tabla4_incidencia_tamano_firma.csv` |
| Tabla 5. Efecto estimado en el empleo (Monte Carlo) | `output_tablas/tabla5_montecarlo_empleo.csv` |
| Tabla 6. Sensibilidad a la elasticidad | `output_tablas/tabla5b_sensibilidad_elasticidad.csv` |
| Figura 1. Escalón de aportes del art. 20 | `output_plots/grafico1_escalon_art20.png` |
| Figura 2. Distribución salarial (GEIH) | `output_plots/grafico2_distribucion_geih.png` |
| Figura 3. Trampa de aumentos salariales | `output_plots/grafico3_trampa_aumentos.png` |
| Figura 4. Costo por tamaño de empresa | `output_plots/grafico4_costo_tamano_empresa.png` |

En la carpeta `resultados/` se incluyen los CSV de la corrida usada en el artículo, para comparar.

---

## 4. Supuestos principales
- **Costo laboral total:** salario × 1,35 (φ = 1,35), que incluye prestaciones y otras cargas.
- **Tamaño de empresa** (variable `p3069` de la GEIH): micro de 1 a 5 trabajadores, pyme de 6 a 50 y gran empresa de 51 o más.
- **Elasticidades del empleo:** se toman de rangos de la literatura y se muestrean de forma uniforme en el Monte Carlo. La sensibilidad las escala en 50 % hacia abajo y hacia arriba.
- **Análisis estático:** no modela respuestas de comportamiento como el reacomodo de salarios alrededor de los umbrales (*bunching*).

---

## 5. Requisitos
- **R** ≥ 4.2 con: `tidyverse`, `haven`, `here`, `scales`, `writexl`
  ```r
  install.packages(c("tidyverse", "haven", "here", "scales", "writexl"))
  ```
- **Python** ≥ 3.9 con `openpyxl` (solo para el script 06):
  ```bash
  pip install openpyxl
  ```

Es normal que el script 04 muestre avisos de tipo *"Removed N rows containing non-finite values"*. Vienen del recorte del eje en la Figura 3 y no afectan los resultados.

---

