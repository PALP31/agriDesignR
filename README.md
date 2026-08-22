<p align="center">
  <img src="man/figures/agriDesignR_banner.png" alt="agriDesignR Banner" width="100%" style="border-radius: 10px; box-shadow: 0 8px 24px rgba(0,0,0,0.25);">
</p>

<p align="center">
  <a href="https://github.com/PALP31/agriDesignR"><img src="https://img.shields.io/badge/R-v4.0+-276DC3.svg?style=flat-square&logo=R&logoColor=white" alt="R version"></a>
  <a href="https://github.com/PALP31/agriDesignR/actions"><img src="https://img.shields.io/badge/Tests-81%20Passing%20(100%25)-2ecc71.svg?style=flat-square" alt="Tests"></a>
  <a href="https://github.com/PALP31/agriDesignR/blob/main/LICENSE"><img src="https://img.shields.io/badge/License-MIT-blue.svg?style=flat-square" alt="License"></a>
  <a href="https://github.com/PALP31/agriDesignR"><img src="https://img.shields.io/badge/Shiny%20App-Interactive%20GUI-52b788.svg?style=flat-square&logo=RStudio&logoColor=white" alt="Shiny GUI"></a>
  <a href="https://github.com/PALP31/agriDesignR"><img src="https://img.shields.io/badge/Mixed%20Models-lme4%20%7C%20nlme%20%7C%20glmmTMB-00e5bc.svg?style=flat-square" alt="Engines"></a>
</p>

---

# 🌱 agriDesignR <img src="man/figures/logo.png" align="right" width="135" alt="agriDesignR Hex Logo" />

**Motor Asistido de Decisión, Diagnóstico y Modelos Mixtos para Ciencias Agronómicas y Biológicas**


`agriDesignR` es un paquete de R diseñado para cerrar la brecha entre la teoría del diseño experimental y la práctica estadística real en agronomía, biotecnología vegetal y biología experimental. A diferencia de las herramientas estadísticas tradicionales que asumen que el investigador ya conoce la parametrización matemática exacta, `agriDesignR` actúa como un **auditor y motor de decisión asistido integral**:

1. **Antes de Sembrar (Pre-Ensayo)**: Diagnostica gradientes ambientales en invernaderos/campos, recomienda el diseño óptimo (DCA, DBCA, Split-Plot, Split-Split-Plot), calcula réplicas mínimas para garantizar poder estadístico, dibuja el croquis espacial 2D de las mesas y genera la plantilla CSV lista para fenotipar.
2. **Después de Cosechar (Post-Ensayo)**: Audita supuestos con diagnósticos en lenguaje natural, ajusta modelos mixtos multi-motor (`lme4`, `nlme`, `glmmTMB`, `lm`), descompone interacciones complejas en efectos simples, remedia violaciones automáticamente (Box-Cox, `varIdent`, GLMM), calcula la **Eficiencia Relativa ($RE$) de Cochran-Cox**, genera rankings agronómicos con **Cohen's $d$**, produce figuras listas para revistas (*Nature style*) y redacta informes científicos completos en Markdown.
3. **Interfaz Interactiva**: Incluye una **aplicación web Shiny (`launch_app()`)** para ejecutar todo el flujo sin escribir una sola línea de código.

---

## 🏛️ Arquitectura Modular del Paquete

```
   ╔════════════════════════════════════════════════════════════════════════╗
   ║               FASE 1: ANTES DE SEMBRAR (Pre-Ensayo)                    ║
   ╚════════════════════════════════════════════════════════════════════════╝
                                       │
      1. Asistente de Decisión Física  │ plan_experiment(setting = "greenhouse", ...)
         (¿Invernadero? ¿Mesas?        │ ──► Diagnostica gradientes y recomienda
          ¿Factores macro como calor?) │     DCA, DBCA, Split-Plot o Split-Split-Plot
                                       │
      2. Generación del Mapa & Croquis │ generate_layout(design = "RCBD", ...)
         (Aleatorización espacial 2D)  │ ──► Dibuja el mapa de mesas con etiquetas (Plot_ID)
                                       │     y exporta el CSV vacío para fenotipar
                                       ▼
   ╔════════════════════════════════════════════════════════════════════════╗
   ║          [ EJECUCIÓN DEL ENSAYO & COSECHA DE PLANTAS / DATOS ]         ║
   ╚════════════════════════════════════════════════════════════════════════╝
                                       │
                                       ▼
   ╔════════════════════════════════════════════════════════════════════════╗
   ║             FASE 2: DESPUÉS DE COSECHAR (Post-Ensayo)                  ║
   ╚════════════════════════════════════════════════════════════════════════╝
                                       │
      3. Auditoría de Balance          │ check_design()  ──►  suggest_model()
      4. Ajuste Mixto + Supuestos      │ fit_experiment()  ──►  remedy()
      5. Post-Hoc con Letras (CLD)     │ agri_posthoc(..., by = c(...))
      6. Eficiencia Relativa del Bloque│ calc_design_efficiency()
      7. Gráficos & Informe Doctoral   │ plot_publication() + experiment_report()
```

---

## 📦 Instalación

Puedes instalar la versión de desarrollo de `agriDesignR` directamente desde GitHub usando `remotes` o `devtools`:

```r
# Instalar paquete remotes si no lo tienes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")

# Instalar agriDesignR desde GitHub
remotes::install_github("PALP31/agriDesignR")
```

---

## 🖥️ Interfaz Gráfica Interactiva (Shiny App)

Para iniciar la aplicación interactiva en tu navegador web:

```r
library(agriDesignR)

# Lanzar Dashboard Interactivo
launch_app()
```

---

## ⚡ Guía de Inicio Rápido (Línea de Comandos)

### 1. Planificación Pre-Ensayo (Invernadero / Campo)

```r
library(agriDesignR)

# Asistente de diseño para ensayo trifactorial (Temperatura x Riego x Genotipo)
plan <- plan_experiment(
  setting = "greenhouse",
  treatments = list(
    temperature = c("22C", "36C"),
    irrigation = c("Well_Watered", "Drought"),
    genotype = paste0("G", 1:4)
  ),
  whole_plot_factor = "temperature",
  sub_plot_factor = "irrigation",
  sub_sub_plot_factor = "genotype",
  spatial_gradients = "table_to_table"
)
print(plan)

# Generar croquis espacial y exportar plantilla CSV de siembra
lay <- generate_layout(
  design = "Split-Split-Plot",
  treatments = list(
    temperature = c("22C", "36C"),
    irrigation = c("Well_Watered", "Drought"),
    genotype = paste0("G", 1:4)
  ),
  replications = 4,
  seed = 42,
  output_csv = "plan_siembra_invernadero.csv"
)

# Visualizar mapa de mesas en 2D
plot(lay)
```

---

### 2. Análisis Post-Cosecha con Modelos Mixtos y Post-Hoc

```r
# Cargar datos de estrés térmico en Trigo Duro
data("wheat_splitplot")

# 1. Ajuste del modelo mixto con grados de libertad Kenward-Roger y ANOVA Tipo III
fit <- fit_experiment(
  data = wheat_splitplot,
  response = "grain_yield",
  main_plot = "temperature",
  sub_plot = "genotype",
  block = "block"
)
print(fit)

# 2. Comparaciones múltiples de Tukey con letras compactas (CLD)
post <- agri_posthoc(fit, trt = "genotype", method = "tukey")
print(post)

# 3. Descomposición en Efectos Simples (genotipos dentro de cada temperatura)
post_simples <- agri_posthoc(fit, trt = "genotype", by = "temperature", method = "tukey")
print(post_simples)

# 4. Soluciones automáticas si hay violaciones (Box-Cox / varIdent)
rem <- remedy(fit, method = "auto")
print(rem)

# 5. Eficiencia Relativa del Bloqueo (Cochran & Cox)
eff <- calc_design_efficiency(fit)
print(eff)

# 6. Ranking Biológico y Tamaños de Efecto (Cohen's d)
rnk <- agri_ranking(fit, trt = "genotype", control = "G1")
print(rnk)

# 7. Gráfico listo para publicación (Estilo Nature / Crop Science)
p <- plot_publication(fit, type = "bar", palette = "forest")
# ggplot2::ggsave("figura_rendimiento.pdf", p, width = 8, height = 5)

# 8. Informe Científico Completo en Markdown
reporte <- experiment_report(fit, output_file = "informe_trigo_calor.md")
print(reporte)
```

---

## 🧪 Datasets Agronómicos Integrados

* **`wheat_splitplot`**: Ensayo Split-Plot de estrés por calor (Control vs 36°C) en 5 genotipos de trigo duro (*Triticum durum*) con 4 bloques.
* **`maize_3way_factorial`**: Ensayo trifactorial (Temperatura $\times$ Riego $\times$ Genotipo) en maíz evaluando biomasa y SPAD.
* **`tomato_rcbd`**: Ensayo DBCA de fertilización nitrogenada en tomate con unidades perdidas y covariable de densidad de plantas.
* **`maize_repeated`**: Medidas repetidas longitudinales de biomasa en maíz bajo 3 regímenes de riego a lo largo de 5 semanas.
* **`fungicide_crd`**: Ensayo DCA con variable discreta (conteos) para modelos Poisson y pruebas no paramétricas (Kruskal-Wallis / Dunn).

---

## 👨‍💻 Autor & Contacto
* **Autor**: **Paul Lopez** (Estudiante del Doctorado en Biotecnología Vegetal | Profesor Universitario de Aplicaciones Estadísticas (Pregrado))
* **Afiliación**: Pontificia Universidad Católica de Chile
* **GitHub**: [@PALP31](https://github.com/PALP31)
* **Licencia**: MIT License (2026)

