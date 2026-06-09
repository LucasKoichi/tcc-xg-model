# ---- Visualização: Mapa de Chutes no Campo ----

library(ggplot2)
library(ggsoccer)
library(dplyr)

# 1. Carregando os dados e o modelo dos scripts anteriores
# Lê o dataframe salvo no script 01
chutes_modelo <- read.csv("dados_limpos_copa22.csv") 

# Lê o modelo estatístico salvo no script 02
modelo_xg <- readRDS("modelo_xg_final.rds")

# 2. Calculando o xG para todos os chutes da base
chutes_modelo$xg_previsto <- 
  predict(modelo_xg, newdata = chutes_modelo, type = "response")

# 3. Construindo o Mapa do Campo
mapa_xg <- ggplot(chutes_modelo) +
  
  # Desenha o campo usando as dimensões nativas do StatsBomb (120x80)
  annotate_pitch(dimensions = pitch_statsbomb, 
                 colour = "white", 
                 fill = "#2c3e50") + # Um tom de azul escuro elegante para o fundo
  
  # Adiciona os chutes como pontos
  geom_point(aes(x = location.x, y = location.y, 
                 size = xg_previsto,           # Tamanho da bolinha = xG
                 color = as.factor(is_goal)),  # Cor = Foi gol ou não?
             alpha = 0.7) +
  
  # Configura as cores (Vermelho para não-gol, Amarelo/Dourado para gol)
  scale_color_manual(values = c("0" = "#ff4d4d", "1" = "#ffcc00"), 
                     labels = c("Não Gol", "Gol"),
                     name = "Resultado real") +
  
  # Ajusta a escala de tamanho das bolinhas
  scale_size_continuous(name = "xG (Probabilidade)", 
                        range = c(1, 6)) +
  
  # Foca apenas na metade ofensiva do campo (do meio-campo x=60 até o gol x=120)
  coord_cartesian(xlim = c(60, 120), ylim = c(0, 80)) +
  
  # Limpa os eixos numéricos e aplica o tema de campo
  theme_pitch() +
  
  # Títulos
  labs(title = "Mapa de Expected Goals (xG) - Copa do Mundo 2022",
       subtitle = "O tamanho do círculo indica a probabilidade matemática do gol",
       caption = "Dados: StatsBomb | Modelo: Regressão Logística") +
  
  # Ajusta a posição da legenda
  theme(legend.position = "right",
        plot.title = element_text(face = "bold", size = 14))

# Exibe o gráfico
print(mapa_xg)

# 4. Exportando o gráfico em alta resolução para usar no documento do TCC
ggsave("mapa_xg_copa2022.png", plot = mapa_xg, width = 10, height = 6, dpi = 300)
