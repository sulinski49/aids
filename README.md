# =========================================================
# GRÁFICO DE SÉRIE TEMPORAL ANUAL
# PADRÃO MINISTÉRIO DA SAÚDE
# =========================================================

# ---------------------------------------------------------
# 1. CARREGAR PACOTES
# ---------------------------------------------------------
library(readxl)
library(ggplot2)
library(dplyr)
library(forcats)
library(lubridate)
library(scales)

# ---------------------------------------------------------
# 2. IMPORTAR BASE
# ---------------------------------------------------------
dados_geral <- read_excel(
  "C:/Users/sandra.aguilera/Desktop/12. SCRIPTS DO R_AIDS/AIDS/Aids sandra.xls"
)

# ---------------------------------------------------------
# 3. TRATAMENTO DOS DADOS
# ---------------------------------------------------------

dados_geral <- dados_geral %>%
  
  # Convertendo data
  mutate(
    
    DT_DIAG = as.Date(DT_DIAG)
    
  ) %>%
  
  # Removendo datas inválidas
  filter(
    
    !is.na(DT_DIAG)
    
  ) %>%
  
  # Criando variável ano
  mutate(
    
    ano = year(DT_DIAG)
    
  )

# ---------------------------------------------------------
# 4. BASE ANUAL
# ---------------------------------------------------------

aids_anual <- dados_geral %>%
  
  filter(
    
    ano >= 2001,
    !is.na(FAIXA_ETARIA)
    
  ) %>%
  
  # Agrupando por ano e faixa etária
  group_by(
    
    ano,
    FAIXA_ETARIA
    
  ) %>%
  
  # Contagem de casos
  summarise(
    
    casos = n(),
    .groups = "drop"
    
  ) %>%
  
  # Ordenando faixa etária
  mutate(
    
    FAIXA_ETARIA = fct_inorder(FAIXA_ETARIA)
    
  )

# ---------------------------------------------------------
# 5. GRÁFICO GERAL
# ---------------------------------------------------------

grafico_geral <- ggplot(
  
  data = aids_anual,
  
  aes(
    
    x = ano,
    y = casos,
    color = FAIXA_ETARIA
    
  )
  
) +
  
  # Linha
  geom_line(
    
    linewidth = 1
    
  ) +
  
  # Pontos
  geom_point(
    
    size = 2
    
  ) +
  
  # Escala eixo X
  scale_x_continuous(
    
    breaks = seq(
      min(aids_anual$ano),
      max(aids_anual$ano),
      by = 1
    )
    
  ) +
  
  # Escala eixo Y
  scale_y_continuous(
    
    labels = comma
    
  ) +
  
  # Títulos
  labs(
    
    title = "Casos de HIV/AIDS global por faixa etária",
    
    subtitle = "Série temporal anual",
    
    x = "Ano do diagnóstico",
    
    y = "Número de casos",
    
    color = "Faixa etária",
    
    caption = "Fonte: SINAN"
    
  ) +
  
  # Tema padrão Ministério da Saúde
  theme_classic() +
  
  theme(
    
    plot.title = element_text(
      size = 16,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 12
    ),
    
    axis.title = element_text(
      face = "bold"
    ),
    
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    
    panel.border = element_rect(
      
      color = "black",
      fill = NA,
      linewidth = 0.5
      
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      face = "bold"
    )
    
  )

# Exibindo gráfico geral
grafico_geral

# ---------------------------------------------------------
# 6. GRÁFICO FACETADO
# ---------------------------------------------------------

grafico_facetado <- ggplot(
  
  data = aids_anual,
  
  aes(
    
    x = ano,
    y = casos,
    group = FAIXA_ETARIA,
    color = FAIXA_ETARIA
    
  )
  
) +
  
  # Linha
  geom_line(
    
    linewidth = 0.9
    
  ) +
  
  # Facetas
  facet_wrap(
    
    ~FAIXA_ETARIA,
    scales = "fixed",
    ncol = 3
    
  ) +
  
  # Escala eixo X
  scale_x_continuous(
    
    breaks = seq(
      2000,
      max(aids_anual$ano, na.rm = TRUE),
      by = 5
    ),
    
    limits = c(
      2000,
      max(aids_anual$ano, na.rm = TRUE)
    )
    
  ) +
  
  # Escala eixo Y
  scale_y_continuous(
    
    labels = comma
    
  ) +
  
  # Paleta semelhante ao Ministério da Saúde
  scale_color_brewer(
    
    palette = "Dark2"
    
  ) +
  
  # Títulos
  labs(
    
    title = "Casos de HIV/AIDS segundo faixa etária",
    
    subtitle = "Série temporal anual, 2001 a 2025",
    
    x = NULL,    
    y = "Número de casos",
    
    caption = "Fonte: SINAN, 2026. Dados sujeitos a alterações."
    
  ) +
  
  # Tema clássico
  theme_classic() +
  
  # Ajustes visuais
  theme(
    
    # Título
    plot.title = element_text(
      size = 16,
      face = "bold",
      hjust = 0
    ),
    
    # Subtítulo
    plot.subtitle = element_text(
      size = 11
    ),
    
    # Texto dos eixos
    axis.title = element_text(
      face = "bold",
      size = 11
    ),
    
    # Texto eixo X
    axis.text.x = element_text(
      size = 8,
      angle = 45,
      hjust = 1
    ),
    
    # Texto eixo Y
    axis.text.y = element_text(
      size = 8
    ),
    
    # Faixas das facetas
    strip.text = element_text(
      size = 9,
      face = "bold"
    ),
    
    # Removendo legenda
    legend.position = "none",
    
    # Espaçamento
    panel.spacing = unit(1, "lines"),
    
    # Removendo grades
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    # Fonte
    text = element_text(
      family = "sans"
    )
    
  )

# Exibindo gráfico
grafico_facetado

# =========================================================
# 8. EXPORTAR EM ALTA RESOLUÇÃO
# =========================================================

ggsave(
  filename = "C:/Users/sandra.aguilera/Desktop/12. SCRIPTS DO R_AIDS/AIDS/piramide_etaria_ms.png",
  plot = grafico_facetado,
  width = 9,
  height = 6,
  dpi = 300,
  bg = "white"
)

