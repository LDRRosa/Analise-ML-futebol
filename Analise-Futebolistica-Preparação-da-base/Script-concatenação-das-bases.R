# Instale os pacotes caso não os tenha:
# install.packages(c("dplyr", "readr", "stringr", "stringi"))

library(dplyr)
library(readr)
library(stringr)
library(stringi)

# 1. Carregar os dados
# Substitua os nomes dos arquivos pelos nomes exatos extraídos dos downloads do Kaggle
# A base do Transfermarkt costuma ter vários arquivos, o principal é o 'players.csv'
stats_24_25 <- read_csv("D:/projetos/R-Studio/Analise-Futebolistica-Preparação-da-base/dados/players_data-2024_2025 (1).csv")
valores_mercado <- read_csv("D:/projetos/R-Studio/Analise-Futebolistica-Preparação-da-base/dados/players.csv") 

# 2. Normalizar os nomes para garantir um Join perfeito
# Removemos acentos e passamos tudo para letras minúsculas
stats_24_25 <- stats_24_25 %>%
  mutate(nome_chave = str_to_lower(Player), # Assumindo que a coluna se chama 'Player'
         nome_chave = stri_trans_general(nome_chave, "Latin-ASCII"))

valores_mercado <- valores_mercado %>%
  mutate(nome_chave = str_to_lower(name), # Assumindo que a coluna se chama 'name'
         nome_chave = stri_trans_general(nome_chave, "Latin-ASCII"))


# 1. Preparar base de Estatísticas
stats_24_25 <- stats_24_25 %>%
  mutate(nome_chave = str_to_lower(Player),
         nome_chave = stri_trans_general(nome_chave, "Latin-ASCII"),
         # A base do FBref (Hubert Sidorowicz) costuma ter a coluna 'Born' com o ano
         ano_nascimento = as.numeric(Born)) %>% 
  # Se um jogador jogou por 2 clubes, ele aparece 2 vezes. 
  # O distinct abaixo mantém apenas a primeira ocorrência do jogador para evitar duplicação.
  # (Se quiser somar as estatísticas dos 2 clubes, seria necessário um group_by e summarise)
  distinct(nome_chave, ano_nascimento, .keep_all = TRUE)

# 2. Preparar base de Valores (Transfermarkt)
stats_limpo <- stats_24_25 %>%
  group_by(nome_chave) %>%
  summarise(
    # Para colunas de texto, pegamos a primeira ocorrência ou juntamos os nomes
    Player = first(Player),
    Pos = first(Pos), # Adapte para 'Position' se esse for o nome na sua base
    Age = max(Age, na.rm = TRUE), # Mantém a idade correta sem somar
    Squad = paste(unique(Squad), collapse = " & "), # Ex: "Juventus & Aston Villa"
    
    # Soma TODAS as outras colunas que são números (Minutos, Gols, Desarmes, etc.)
    # O comando !any_of impede que variáveis que não devem ser somadas entrem na conta
    across(where(is.numeric) & !any_of(c("Age", "Born", "Rk")), ~ sum(.x, na.rm = TRUE)),
    
    .groups = "drop"
  )

# 3. Fazer o cruzamento usando as DUAS chaves (Nome e Ano de Nascimento)
base_combinada <- stats_24_25 %>%
  inner_join(
    valores_mercado %>% select(nome_chave, ano_nascimento, market_value_in_eur), 
    by = c("nome_chave", "ano_nascimento")
  ) %>%
  filter(!is.na(market_value_in_eur))

# Lista o nome de todas as colunas da sua base combinada
names(base_combinada)





 

# 4. Separar os dados por posição
# Supondo que a coluna de posição na base de stats se chame 'Pos' ou 'Position'
coluna_posicao <- "Pos" 

# Cria uma lista onde cada elemento é um dataframe de uma posição específica
bases_por_posicao <- base_combinada %>%
  group_split(!!sym(coluna_posicao))

# Extrai os nomes únicos das posições para nomear a lista e os arquivos
nomes_posicoes <- base_combinada %>%
  pull(!!sym(coluna_posicao)) %>%
  unique() %>%
  sort()

names(bases_por_posicao) <- nomes_posicoes

# 5. Salvar cada base em um arquivo CSV independente
lapply(names(bases_por_posicao), function(pos) {
  # Limpa o nome da posição para evitar problemas com nomes de arquivos (ex: espaços ou barras)
  pos_limpa <- str_replace_all(pos, "[^A-Za-z0-9]", "_")
  nome_arquivo <- paste0("dataset_24_25_", pos_limpa, ".csv")
  
  write_csv(bases_por_posicao[[pos]], nome_arquivo)
  message("Base salva com sucesso: ", nome_arquivo, " | Total de jogadores: ", nrow(bases_por_posicao[[pos]]))
})


teste <- read_csv("D:/projetos/R-Studio/Analise-Futebolistica-Preparação-da-base/dataset_24_25_DF.csv") 

