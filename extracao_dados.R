# ---- Extracao dos dados ----

# Instalando as bibliotecas necessarias
# install.packages("tidyverse")
# install.packages("devtools")
# devtools::install_github("statsbomb/StatsBombR")

# Carregando as bibliotecas
library(tidyverse)
library(StatsBombR)

# Buscando as competicoes gratuitas
comp <- FreeCompetitions()

# Filtrando pela Copa do Mundo de 2022
copa_2022 <- comp %>% 
  filter(competition_id == 43 & season_id == 106)

# Buscando todas as partidas dessa competicao
partidas <- FreeMatches(copa_2022)

# Buscando todos os eventos da partida
eventos_brutos <- free_allevents(MatchesDF = partidas, Parallel = TRUE)

# Limpando os dados
eventos_limpos <- allclean(eventos_brutos)

# Filtrando apenas os chutes e trazendo algumas infos relevantes
chutes <- eventos_limpos %>%
  filter(type.name == "Shot") %>% 
  select(match_id, team.name, player.name, location.x, location.y, 
         shot.statsbomb_xg, shot.outcome.name, shot.body_part.name,
         shot.type.name, play_pattern.name) %>%
  mutate(is_goal = ifelse(shot.outcome.name == "Goal", 1, 0))

# Verificando quantidade de chutes buscada
print(paste("Total de chutes baixados:", nrow(chutes)))


# ---- Geometria ----

# Calculando distancia e angulo
chutes_modelo <- chutes %>%
  mutate(
    # Distancia ate o centro do gol
    distancia = sqrt((120 - location.x)^2 + (40 - location.y)^2),
    
    # Angulo (Trigonometria - Lei dos Cossenos Simplificada)
    # Largura do gol no StatsBomb: y entre 36 e 44 aproximadamente
    a = sqrt((120 - location.x)^2 + (36 - location.y)^2), # distancia ate a trave 1
    b = sqrt((120 - location.x)^2 + (44 - location.y)^2), # distancia ate a trave 2 
    c = 8, # largura aproximada do gol (7.32m arredondado para a escala StatsBomb)
    
    # Calculando o angulo em radianos e depois graus
    angulo = acos((a^2 + b^2 - c^2) / (2 * a * b)) * (180/pi)
  ) %>% 
  filter(!is.na(angulo)) # Remove erros de divisao por 0 (chutes em cima da linha)

chutes_modelo %>%
  # Criando faixas de angulo para facilitar a visao
  mutate(faixa_angulo = cut(angulo, breaks = seq(0, 100, by = 10))) %>%
  group_by(faixa_angulo) %>%
  summarise(
    total_chutes = n(),
    gols = sum(is_goal),
    taxa_conversao = gols / total_chutes
  )

ggplot(chutes_modelo, aes(x = location.x, y = location.y, color = angulo)) +
  geom_point(aes(size = is_goal), alpha = 0.6) +
  scale_color_gradient(low = "blue", high = "red") +
  labs(title = "Distribuição de Chutes por Ângulo",
       subtitle = "Copa do Mundo 2022",
       x = "Comprimento do Campo (x)",
       y = "Largura do Campo (y)",
       color = "Ângulo (º)") +
  theme_minimal()

meu_modelo_xg <- glm(is_goal ~ distancia + angulo, 
                     data = chutes_modelo, 
                     family = binomial)

summary(meu_modelo_xg)

chutes_modelo_sem_penalti <- chutes_modelo %>% 
  filter(shot.type.name != "Penalty") %>% 
  mutate(
    is_cabeca = if_else(shot.body_part.name == "Head", 1, 0)
  )

meu_modelo_xg_v2 <- glm(is_goal ~ distancia + angulo + is_cabeca, 
                        data = chutes_modelo_sem_penalti, 
                        family = binomial)

summary(meu_modelo_xg_v2)

write.csv(chutes_modelo_sem_penalti, "dados_limpos_copa22.csv", row.names = FALSE)
