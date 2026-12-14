# Análisis estadístico multivariado de indicadores de desarrollo en América Latina

![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)
![FactoMineR](https://img.shields.io/badge/FactoMineR-PCA-6A1B9A)

Análisis completo de un conjunto de indicadores del Banco Mundial (Indicadores del Desarrollo Mundial) para los países de América Latina en 2017: reducción de dimensionalidad, agrupamiento de países y modelo factorial.

## Indicadores

Acceso a electricidad, desempleo, anemia infantil, crecimiento del PNB, empleo vulnerable, industria como porcentaje del PBI, prevalencia de subalimentación y razón de participación laboral entre mujeres y hombres.

## Método

| Etapa | Técnica |
|---|---|
| Descriptivo | Medidas de variabilidad global, matrices de covarianzas y correlaciones |
| Reducción de dimensión | Componentes principales sobre covarianzas y correlaciones, biplot y aproximación de rango 2 |
| Agrupamiento | Clusters jerárquicos (enlace completo y Ward) sobre las dos primeras componentes, dendrogramas |
| Estructura latente | Prueba de normalidad multivariada de Mardia y análisis factorial por máxima verosimilitud con 1 y 2 factores, comparación de comunalidades |

Las 16 consignas que guían el trabajo están en `consignas.txt` y el script está organizado en 16 partes que siguen ese orden.

## Qué demuestra

- Dominio de PCA, clustering y análisis factorial, y cómo se complementan.
- Interpretación económica de componentes y grupos de países.
- Manejo y limpieza de datos del Banco Mundial en formato largo.

## Ejecución

```r
install.packages(c("readxl", "dplyr", "ggplot2", "tidyr", "psych", "ggcorrplot",
                   "corrplot", "FactoMineR", "ggfortify", "cluster", "factoextra",
                   "mvnormalTest", "e1071", "moments", "plotly"))
source("Analisis_Multivariado.R")
```

## Estructura

```
.
├── Analisis_Multivariado.R
├── Data_Extract_from_IDM_AEM2022.xlsx   # extracción de los Indicadores del Desarrollo Mundial
└── consignas.txt
```

## Fuente de datos

Banco Mundial, World Development Indicators: https://databank.worldbank.org/source/world-development-indicators
