# Exercicio 1 - Amostra
base <- read.csv2("C:/Users/fafba/Documents/bucal/SaudeBucal/dados_saude_bucal.csv")
set.seed(24032006)  # 24 de março de 2006
base1 <- base[sample(nrow(base), 350), ]

# Exercicio 2 
summary_stats <- c(
  media = mean(base1$y, na.rm = TRUE),
  mediana = median(base1$y, na.rm = TRUE),
  percentil_5 = quantile(base1$y, 0.05, na.rm = TRUE),
  percentil_25 = quantile(base1$y, 0.25, na.rm = TRUE),
  percentil_75 = quantile(base1$y, 0.75, na.rm = TRUE),
  percentil_95 = quantile(base1$y, 0.95, na.rm = TRUE),
  minimo = min(base1$y, na.rm = TRUE),
  maximo = max(base1$y, na.rm = TRUE)
)

print(round(summary_stats, 2))

# Exercicio 3

library(dplyr)

base1 |>
  group_by(x2) |>
  summarise(
    n = n(),
    media = mean(y, na.rm = TRUE),
    mediana = median(y, na.rm = TRUE)
  )

# Exercicio 4

library(dplyr)

# Criar categoria combinada
base1 <- base1 |>
  mutate(dor_sexo = paste(x1, x3, sep = "_"))

# Calcular média e mediana para cada combinação
base1 |>
  group_by(dor_sexo) |>
  summarise(
    media = mean(y, na.rm = TRUE),
    mediana = median(y, na.rm = TRUE),
    n = n()
  )


# Exercicio 5

library(dplyr)
library(ggplot2)

# Resumo da mediana por Sexo e Dor de dente
medianas <- base1 |>
  group_by(x3, x1) |>
  summarise(mediana = median(y, na.rm = TRUE), .groups = "drop")

# Gráfico de barras com labels
ggplot(medianas, aes(x = x3, y = mediana, fill = x1)) +
  geom_col(position = position_dodge(0.8), width = 0.6) +
  geom_text(aes(label = round(mediana, 1)),
            position = position_dodge(0.8), vjust = -0.3, size = 4) +
  labs(
    title = "Mediana da Qualidade de Vida por Sexo e Dor de Dente",
    x = "Sexo",
    y = "Mediana da Qualidade de Vida",
    fill = "Dor de Dente"
  ) +
  theme_minimal()