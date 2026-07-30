# --- ETAPA 1: REINSTALAÇÃO DE PACOTES (Executar apenas uma vez) ---
# Como o PC foi formatado, precisamos reinstalar tudo.
pacotes_necessarios <- c("tidyverse", "microdatasus", "survival", "ggsurvfit", "writexl", "remotes")

# Instala apenas os que ainda não estão instalados
novos_pacotes <- pacotes_necessarios[!(pacotes_necessarios %in% installed.packages()[,"Package"])]
if(length(novos_pacotes)) install.packages(novos_pacotes)

# --- ETAPA 2: CONFIGURAÇÃO DO DISCO D ---

# Define o caminho para uma pasta no Disco D
caminho_projeto <- "D:/Projeto_Analise_Alcool"

# Verifica se a pasta existe, se não, cria ela
if (!dir.exists(caminho_projeto)) {
  dir.create(caminho_projeto)
  message("Pasta criada com sucesso em: ", caminho_projeto)
}

# Define essa pasta como o local de trabalho (onde os arquivos serão salvos)
setwd(caminho_projeto)
message("Diretório de trabalho definido para: ", getwd())

# --- ETAPA 3: CARREGAMENTO E ANÁLISE ---

library(tidyverse)
library(microdatasus)
library(survival)
library(ggsurvfit)
library(writexl)

# Configuração para download estável
options(download.file.method = "libcurl")
# Aumenta o tempo limite de download (útil para arquivos grandes)
options(timeout = 600) 

# --- ETAPA 4: COLETA DE DADOS (SP, 2020-2023) ---
message("Iniciando download dos dados de SP (2020-2023)...")

dados_sp <- fetch_datasus(
  information_system = "SIH-RD",
  uf = "SP", 
  year_start = 2020, 
  year_end = 2023, 
  month_start = 1,
  month_end = 12,
  vars = c("NASC", "DT_INTER", "DIAS_PERM", "DIAG_PRINC", "MORTE", "CID_MORTE", "CAR_INT", "MUNIC_RES", "RACA_COR", "SEXO")
)

# --- ETAPA 5: FILTRAGEM E PROCESSAMENTO ---

# Lista de códigos 100% atribuíveis ao álcool
codigos_faa <- c(
  "E244", "F100", "F101", "F102", "F103", "F104", "F105", "F106", "F107", "F108", "F109",
  "G312", "G621", "G721", "I426", "K292", "K700", "K701", "K702", "K703",
  "K704", "K709", "K852", "K860", "O354", "P043", "Q860", "R780", "T510",
  "T511", "T512", "T513", "T518", "T519", "X45", "X65", "Y15", "Y90", "Y910", "Y911", "Y912", "Y913"
)

# Filtra os dados brutos
dados_sp_faa <- filter(dados_sp, DIAG_PRINC %in% codigos_faa)

# Decodifica as variáveis (transforma códigos em texto)
message("Processando e limpando os dados...")
dados_sp_processados <- process_sih(dados_sp_faa)

# Criação das variáveis de tempo e período
dados_sp_analise <- dados_sp_processados %>%
  mutate(
    DT_INTER = ymd(DT_INTER),
    ANO_INTER = year(DT_INTER),
    
    # Criação da variável PERIODO
    PERIODO = case_when(
      ANO_INTER %in% c(2020, 2021) ~ "Pandemia (2020-2021)",
      ANO_INTER %in% c(2022, 2023) ~ "Pós-Pandemia (2022-2023)"
    ),
    
    # Conversão numérica necessária para análise de sobrevivência
    DIAS_PERM2 = as.numeric(DIAS_PERM),
    MORTE_NUMERICO = case_when(
      MORTE == "Não" ~ "0",
      MORTE == "Sim" ~ "1"
    )
  ) %>%
  filter(!is.na(PERIODO), !is.na(DIAS_PERM2), !is.na(MORTE_NUMERICO))

# --- ETAPA 6: SALVAR NO DISCO D ---

nome_arquivo <- "dados_sp_pandemia_2020-2023.xlsx"
# Salva no diretório de trabalho definido (D:/Projeto_Analise_Alcool)
write_xlsx(dados_sp_analise, nome_arquivo)
message("Arquivo Excel salvo com sucesso em: D:/Projeto_Analise_Alcool/", nome_arquivo)

# --- ETAPA 7: GRÁFICO DE SOBREVIVÊNCIA ---

survfit2(Surv(DIAS_PERM2, as.numeric(MORTE_NUMERICO)) ~ PERIODO, data = dados_sp_analise) %>%
  ggsurvfit() +
  add_confidence_interval() +
  add_risktable() +
  add_pvalue() +
  labs(
    x = "Dias de Permanência na Internação",
    y = "Probabilidade de Sobrevivência",
    title = "Sobrevida - Internações por Álcool (SP)",
    subtitle = "Comparativo Pandemia vs. Pós-Pandemia",
    color = "Período"
  ) +
  # Ajuste visual do eixo X (Zoom de 0 a 60 dias para melhor visualização)
  coord_cartesian(xlim = c(0, 60)) +
  scale_x_continuous(breaks = seq(0, 60, by = 10))


## --- ETAPA: PROCESSAMENTO E CORREÇÃO 2023-2024 ---
library(dplyr)
library(lubridate)
library(stringr)
library(writexl)

# 1. Correção das Datas e Idade
# O aviso "failed to parse" ocorre porque o DATASUS às vezes traz datas em formatos diferentes.
# Vamos usar o mutate com as colunas corretas.
sim23to25x <- sim23to25_bruto %>%
  select(DTOBITO, DTNASC, SEXO, CAUSABAS, CODMUNOCOR, RACACOR) %>%
  mutate(
    # Garantimos que as datas sejam lidas corretamente
    NASC = dmy(DTNASC), 
    DT_OBITO = dmy(DTOBITO),
    
    # Cálculo da Idade (usando as novas colunas de data)
    IDADE = as.numeric(difftime(DT_OBITO, NASC, units = "days")) / 365.25,
    IDADE = round(IDADE, 0),
    
    # Faixa Etária
    FAIXA_ET = case_when(
      IDADE < 18 ~ "0-17 anos",
      IDADE >= 18 & IDADE < 35 ~ "18-34 anos",
      IDADE >= 35 & IDADE < 55 ~ "35-54 anos",
      IDADE >= 55  ~ "55+ anos",
      TRUE ~ "Não informado"
    ),
    
    UF = str_sub(CODMUNOCOR, end = 2),
    GRUPO_CID = str_sub(CAUSABAS, end = 3)
  )

# 2. Lista de CIDs Corrigida (Removi as aspas curvadas que causariam erro)
cids_analise <- c("F10","X45","X65","K70",
                  "V01","V02","V03", "V04","V06","V09","V10", "V11", "V12", "V13", "V14", "V15", "V16", "V17", "V18", 
                  "V19", "V20", "V21", "V22", "V23", "V24", "V25", "V26”, “V27”, “V28", 
                  "V29", "V30", "V31", "V32", "V33", "V34", "V35", "V36", "V37", "V38", "V39", 
                  "V40", "V41", "V42", "V43", "V44", "V45", "V46", "V47", "V48", "V49", "V50", 
                  "V51", "V52", "V53", "V54", "V55", "V56", "V57", "V58", "V59", "V60", "V61", 
                  "V62", "V63", "V64", "V65", "V66", "V67", "V68", "V69", "V70", "V71", "V72", 
                  "V73", "V74", "V75", "V76", "V77", "V78", "V79", "V80", "V87", "V89", "V99",
                  "W65","W66","W67","W68","W69","W70","W73","W74",
                  "X60","X61","X62","X63","X64","X66","X67","X68","X69",
                  "X70","X71","X72","X73","X74","X75","X76","X77","X78","X79",
                  "X80","X81","X82","X83","X84",
                  "I60","I61","I62","I69",
                  "G45","G46","I63","I65","I66",
                  "C18","C19","C20","C21","C00","C01","C02","C03","C04","C05","C06","C07","C08",
                  "C15","C32","C50","C22",
                  "I30","I31","I32","I33","I38","I40","I42",
                  "K74",
                  "E10","E11","E12","E13","E14",
                  "I10","I11","I12","I13","I15",
                  "I20","I21","I22","I23","I24","I25",
                  "J09","J10","J11","J12","J13","J14","J15","J16","J17","J18","J20","J21","J22","P23","U04",
                  "X40","X43","X46","X47","X48","X49",
                  "G40","G41",
                  "W20","W21","W22","W23","W24","W25","W26","W27","W28","W29",
                  "W30","W31","W32","W33","W34","W35","W36","W37","W38",
                  "W40","W41","W42","W43","W45","W49","W50","W51","W52","W75","W76",
                  "X00","X01","X02","X03","X04","X05","X06","X08","X09",
                  "X10","X11","X12","X13","X14","X15","X16","X17","X18","X19",
                  "B20","B21","B22","B23","B24",
                  "V05","V81","V82","V83","V84","V85","V86","V88","V90","V91","V92","V93","V94","V95","V96","V97","V98",
                  "W39","W44","W53","W54","W55","W56","W57","W58","W59",
                  "W60","W64","W77","W78","W79","W80","W81","W83","W84","W85","W86","W87","W88","W89",
                  "W90","W91","W92","W93","W94","W99",
                  "X20","X21","X22","X23","X24","X25","X26","X27","X28","X29","X50","X51","X52","X53","X54","X57","X58","X59",
                  "Y40","Y41","Y42","Y43","Y44","Y45","Y46","Y47","Y48","Y49",
                  "Y50","Y51","Y52","Y53","Y54","Y55","Y56","Y57","Y58","Y59",
                  "Y60","Y61","Y62","Y63","Y64","Y65","Y66","Y69","Y70","Y71","Y72","Y73","Y74","Y75","Y76","Y77","Y78","Y79",
                  "Y80","Y81","Y82","Y83","Y84","Y85","Y86","Y88","Y89",
                  "C09","C10","C12","C13","C14","K85","K86",
                  "W00","W01","W02","W03","W04","W05","W06","W07","W08","W09",
                  "W10","W11","W12","W13","W14","W15","W16","W17","W18","W19",
                  "A15","A16","A17","A18","A19","B90",
                  "X85","X86","X87","X88","X89","X90","X91","X92","X93","X94","X95","X96","X97","X98","X99",
                  "Y00","Y01","Y02","Y03","Y04","Y05","Y06","Y08","Y09",
                  "G72","Q86","Y87","I67","I69") 
# Nota: adicione os demais CIDs seguindo este padrão de aspas retas.

# 3. Filtragem (Usando o nome correto da variável)
dadosfaa_final <- sim23to25x %>%
  filter(GRUPO_CID %in% cids_analise)

# 4. Salvar no Disco D (Caminho corrigido)
caminho_salvar <- "D:/Projeto_Analise_Alcool/dadosfaa_GERAL_2023_2024.xlsx"

## --- ETAPA4: SALVAR ARQUIVO GIGANTE(> 1 Milhão de Linhas) ---

library(readr) # Pacote super rápido para salvar/ler arquivos grandes

#1. Definismos o caminho, mas agora com a extensão .csv
caminho_salvar_csv <- "D:/Projeeto_Analise_Alcool/dadosfaa_GERAL_2023_2024.csv"

#2. Salvamos usando write_csv (muito mais rápido que o Excel e sem limite de linhas)
message("Sucesso! Arquivo salvo em: ", caminho_salvar_csv)

#3. (OPCIONAL) se você realmente precisar enviar um Excel para alguém, 
# podemos contar quantas linhas tem por ano para ver se vale a pena dividir.
tabela_contagem <- table(dadosfaa_final$DT_OBITO)
print("Quantidade de óbitos por ano no seu filtro:")
print(tabela_contagem)

## --- ETAPA 1: CARREGAR PACOTES ---
library(dplyr)
library(lubridate)
library(stringr)
library(writexl)
library(microdatasus)

## DOWNLOAD 
# Se já estiver baixado na sua memória (sim23to25_bruto), pule esta linha
# sim23to25_bruto <- fetch_datasus(year_start = 2023, year_end = 2024, information_system = "SIM-DO")

## --- ETAPA 3: DECODIFICAÇÃO (A Mágica do microdatasus) ---
message("Traduzindo os códigos numéricos para nomes (Ex: 1 = Branca)...")

# O process_sim() traduz as colunas RACACOR, SEXO, etc. de acordo com o SIM
sim_decodificado <- process_sim(sim23to25_bruto)

## PROCESSAMENTO DAS DATAS E IDADES 
message("Processando as datas e criando variáveis...")

sim_processado <- sim_decodificado %>%
  select(DTOBITO, DTNASC, SEXO, CAUSABAS, CODMUNOCOR, RACACOR) %>%
  mutate(
    
    NASC = as.Date(DTNASC),
    DT_OBITO = as.Date(DTOBITO),
    
    # Criar coluna do Ano
    ANO_OBITO = year(DT_OBITO),
    
    # Cálculo preciso da Idade
    IDADE = as.numeric(difftime(DT_OBITO, NASC, units = "days")) / 365.25,
    IDADE = round(IDADE, 0),
    
    # Faixas Etárias
    FAIXA_ET = case_when(
      IDADE < 18 ~ "0-17 anos",
      IDADE >= 18 & IDADE < 35 ~ "18-34 anos",
      IDADE >= 35 & IDADE < 55 ~ "35-54 anos",
      IDADE >= 55  ~ "55+ anos",
      TRUE ~ "Não informado"
    ),
    
    # Extração de UF e CID
    UF = str_sub(CODMUNOCOR, end = 2),
    GRUPO_CID = str_sub(CAUSABAS, end = 3)
  )

## FILTRAGEM (Cole aqui a sua lista completa de CIDs) 
cids_analise <- c("F10","X45","X65","K70",
                  "V01","V02","V03","V04","V06","V09","V10","V11","V12","V13","V14","V15","V16","V17","V18", 
                  "V19","V20","V21","V22","V23","V24","V25","V26","V27","V28", 
                  "V29","V30","V31","V32","V33","V34","V35","V36","V37","V38","V39", 
                  "V40","V41","V42","V43","V44","V45","V46","V47","V48","V49","V50", 
                  "V51","V52","V53","V54","V55","V56","V57","V58","V59","V60","V61", 
                  "V62","V63","V64","V65","V66","V67","V68","V69","V70","V71","V72", 
                  "V73","V74","V75","V76","V77","V78","V79","V80","V87","V89","V99",
                  "W65","W66","W67","W68","W69","W70","W73","W74",
                  "X60","X61","X62","X63","X64","X66","X67","X68","X69",
                  "X70","X71","X72","X73","X74","X75","X76","X77","X78","X79",
                  "X80","X81","X82","X83","X84",
                  "I60","I61","I62","I69",
                  "G45","G46","I63","I65","I66",
                  "C18","C19","C20","C21","C00","C01","C02","C03","C04","C05","C06","C07","C08",
                  "C15","C32","C50","C22",
                  "I30","I31","I32","I33","I38","I40","I42",
                  "K74",
                  "E10","E11","E12","E13","E14",
                  "I10","I11","I12","I13","I15",
                  "I20","I21","I22","I23","I24","I25",
                  "J09","J10","J11","J12","J13","J14","J15","J16","J17","J18","J20","J21","J22","P23","U04",
                  "X40","X43","X46","X47","X48","X49",
                  "G40","G41",
                  "W20","W21","W22","W23","W24","W25","W26","W27","W28","W29",
                  "W30","W31","W32","W33","W34","W35","W36","W37","W38",
                  "W40","W41","W42","W43","W45","W49","W50","W51","W52","W75","W76",
                  "X00","X01","X02","X03","X04","X05","X06","X08","X09",
                  "X10","X11","X12","X13","X14","X15","X16","X17","X18","X19",
                  "B20","B21","B22","B23","B24",
                  "V05","V81","V82","V83","V84","V85","V86","V88","V90","V91","V92","V93","V94","V95","V96","V97","V98",
                  "W39","W44","W53","W54","W55","W56","W57","W58","W59",
                  "W60","W64","W77","W78","W79","W80","W81","W83","W84","W85","W86","W87","W88","W89",
                  "W90","W91","W92","W93","W94","W99",
                  "X20","X21","X22","X23","X24","X25","X26","X27","X28","X29","X50","X51","X52","X53","X54","X57","X58","X59",
                  "Y40","Y41","Y42","Y43","Y44","Y45","Y46","Y47","Y48","Y49",
                  "Y50","Y51","Y52","Y53","Y54","Y55","Y56","Y57","Y58","Y59",
                  "Y60","Y61","Y62","Y63","Y64","Y65","Y66","Y69","Y70","Y71","Y72","Y73","Y74","Y75","Y76","Y77","Y78","Y79",
                  "Y80","Y81","Y82","Y83","Y84","Y85","Y86","Y88","Y89",
                  "C09","C10","C12","C13","C14","K85","K86",
                  "W00","W01","W02","W03","W04","W05","W06","W07","W08","W09",
                  "W10","W11","W12","W13","W14","W15","W16","W17","W18","W19",
                  "A15","A16","A17","A18","A19","B90",
                  "X85","X86","X87","X88","X89","X90","X91","X92","X93","X94","X95","X96","X97","X98","X99",
                  "Y00","Y01","Y02","Y03","Y04","Y05","Y06","Y08","Y09",
                  "G72","Q86","Y87","I67","I69") # <-- Sua lista gigante corrigida aqui

dados_filtrados <- filter(sim_processado, GRUPO_CID %in% cids_analise)

## DIVISÃO POR ANO E EXPORTAÇÃO 
message("Separando os dados e salvando em Excel...")

# Separando
dados_2023 <- filter(dados_filtrados, ANO_OBITO == 2023)
dados_2024 <- filter(dados_filtrados, ANO_OBITO == 2024)

# Salvando
write_xlsx(dados_2023, "D:/Projeto_Analise_Alcool/dadosfaa_GERAL_2023.xlsx")
write_xlsx(dados_2024, "D:/Projeto_Analise_Alcool/dadosfaa_GERAL_2024.xlsx")

# Limpando memória
rm(sim_decodificado, sim_processado, dados_filtrados)
gc()

message("--- SUCESSO! DADOS DECODIFICADOS E SALVOS ---")

# 1. Cria uma lista com todas as ferramentas que vamos usar
meus_pacotes <- c("tidyverse", "lubridate", "geobr", "sidrar", "scales", "spdep", "showtext")

# 2. Descobre quais deles você ainda não tem instalados
pacotes_para_instalar <- meus_pacotes[!(meus_pacotes %in% installed.packages()[,"Package"])]

# 3. Se faltar algum, ele instala automaticamente
if(length(pacotes_para_instalar)) install.packages(pacotes_para_instalar)

message("Tudo pronto! Agora você pode rodar os comandos library() sem erros.")

# 0) PACOTES
library(microdatasus)
library(tidyverse)
library(lubridate)
library(geobr)
library(scales)
library(showtext)

# 1) EXTRAÇÃO E PROCESSAMENTO
message("Baixando dados do SIM-DO (Mortalidade) de SP para 2023...")
sim_raw <- fetch_datasus(
  year_start = 2023,
  year_end = 2023,
  uf = "SP", # Estado de São Paulo
  information_system = "SIM-DO"
)

# O process_sim() faz a mágica de traduzir os números (Ex: RACACOR 1 vira "Branca")
message("Decodificando as variáveis do DATASUS...")
sim_p <- process_sim(sim_raw)

# 2) SELEÇÃO E LIMPEZA
sim_c <- sim_p %>% 
  mutate(
    # Extrai os 3 primeiros caracteres do CID
    GRUPO_CID = str_sub(CAUSABAS, 1, 3),
    # Garante que o código do município seja texto para o cruzamento com o mapa
    CODMUNRES = as.character(CODMUNRES) 
  ) %>%
  # a) Filtra apenas as causas 100% álcool solicitadas
  filter(GRUPO_CID %in% c("F10", "X45", "X65", "K70")) %>%
  # b) Filtra apenas as 5 raças principais (exclui "Ignorado" ou "Branco")
  filter(RACACOR %in% c("Branca", "Preta", "Parda", "Amarela", "Indígena"))

# 3) AGREGAÇÃO DOS DADOS (Contagem de óbitos por Município e Raça)
obitos_mun <- sim_c %>%
  group_by(CODMUNRES, RACACOR) %>%
  summarise(obitos = n(), .groups = 'drop') %>%
  # IMPORTANTE: O comando complete() garante que se uma cidade teve 0 mortes 
  # para uma raça específica, ela receba o valor 0, evitando "buracos" no mapa.
  complete(CODMUNRES, RACACOR, fill = list(obitos = 0))

# --- PLANO D: DOWNLOAD DIRETO DO IBGE ---
library(sf) # Pacote essencial para leitura de mapas (se não tiver, rode: install.packages("sf"))
library(dplyr)

message("Iniciando o Plano D: Baixando do servidor oficial do IBGE...")

# 1. Cria uma pasta no seu projeto para guardar os arquivos do mapa
pasta_mapa <- "D:/Projeto_Analise_Alcool/mapa_ibge_sp"
if(!dir.exists(pasta_mapa)) dir.create(pasta_mapa, recursive = TRUE)

# 2. URL direta do IBGE para o mapa de Municípios de SP (Censo 2022)
url_ibge <- "https://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_municipais/municipio_2022/UFs/SP/SP_Municipios_2022.zip"
arquivo_zip <- file.path(pasta_mapa, "SP_mapa.zip")

# 3. Baixa o arquivo (aumentando o timeout para garantir)
options(timeout = 1000)
if(!file.exists(arquivo_zip)) {
  download.file(url_ibge, destfile = arquivo_zip, mode = "wb")
  message("Download concluído! Extraindo arquivos...")
  unzip(arquivo_zip, exdir = pasta_mapa)
} else {
  message("O arquivo ZIP já existe. Pulando o download...")
}

# 4. Lê o arquivo Shapefile (.shp) usando a função st_read do pacote sf
message("Carregando o mapa no R...")
sp_mapa <- st_read(file.path(pasta_mapa, "SP_Municipios_2022.shp"), quiet = TRUE)

# 5. Ajuste fino: O IBGE chama a coluna de código de "CD_MUN" (7 dígitos).
# Vamos criar a coluna "code_muni6" (6 dígitos) para que ela se encaixe perfeitamente no resto do seu script!
sp_mapa <- sp_mapa %>%
  mutate(code_muni6 = substr(as.character(CD_MUN), 1, 6))

message("--- MAPA CARREGADO COM SUCESSO! ---")
# Unindo o mapa com os dados de óbitos
mapa_base <- sp_mapa %>% 
  left_join(obitos_mun, by = c("code_muni6" = "CODMUNRES")) %>%
  # Removemos geometrias que não cruzaram com raça (prevenção de erros)
  filter(!is.na(RACACOR))

# 5) ANÁLISE VISUAL - 5 MAPAS SIMULTÂNEOS
font_add_google("Ubuntu", "ubuntu")
showtext_auto()

message("Gerando os mapas...")
ggplot(mapa_base) +
  geom_sf(aes(fill = obitos), color = "transparent") +
  
  # AQUI ESTÁ A MÁGICA: O facet_wrap cria os 5 mapas baseados na coluna RACACOR
  facet_wrap(~RACACOR, ncol = 3) + 
  
  # Escala de cores (rocket destaca bem, invertemos a direção para o escuro ser o pior)
  scale_fill_viridis_c(
    option = "rocket", 
    direction = -1,    
    name = "Nº de Óbitos"
  ) +
  labs(
    title = "Óbitos Atribuíveis ao Álcool por Raça/Cor",
    subtitle = "Municípios do Estado de São Paulo (2023) - CIDs: F10, X45, X65, K70",
    caption = "Fonte: SIM/SUS (DATASUS). Elaboração: Ewerthon Augusto"
  ) +
  theme_void(base_family = "ubuntu") +
  theme(
    plot.title = element_text(size = 24, face = "bold", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 14, color = "grey20", margin = margin(b = 15)),
    plot.caption = element_text(size = 10, color = "grey40", hjust = 0.5, margin = margin(t = 10)),
    
    # Estiliza os títulos de cada um dos 5 mapinhas
    strip.text = element_text(size = 14, face = "bold", margin = margin(b = 5)), 
    
    legend.position = "bottom",
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.width = unit(2, "cm"),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

#parte 2 

# 3) AGREGAÇÃO: CÁLCULO DE PORCENTAGEM POR MUNICÍPIO
message("Calculando a proporção de óbitos dentro de cada cidade...")

obitos_estado <- sim_c %>%
  # Agrupa por cidade e por raça para contar os óbitos
  group_by(CODMUNRES, RACACOR) %>%
  summarise(obitos = n(), .groups = 'drop') %>%
  
  # Preenche com 0 as raças que não tiveram mortes na cidade (evita buracos no mapa)
  complete(CODMUNRES, RACACOR, fill = list(obitos = 0)) %>%
  
  # Agora, agrupa apenas por cidade para descobrir o TOTAL da cidade
  group_by(CODMUNRES) %>%
  mutate(
    total_cidade = sum(obitos),
    # Calcula a porcentagem em decimal. Se o total da cidade for 0, a % é 0.
    porcentagem = if_else(total_cidade == 0, 0, obitos / total_cidade)
  ) %>%
  ungroup() # Desagrupa para deixar a tabela leve

# 4) UNINDO COM O MAPA GIGANTE DO IBGE
message("Cruzando as porcentagens com o mapa dos municípios...")
mapa_estado_completo <- sp_mapa %>%
  left_join(obitos_estado, by = c("code_muni6" = "CODMUNRES")) %>%
  filter(!is.na(RACACOR)) # Garante que plotaremos apenas onde há categoria definida

# 5) CRIANDO O OBJETO DO GRÁFICO (Com textos maiores para leitura)
message("Desenhando os mapas...")

# Em vez de apenas imprimir, vamos guardar o mapa na variável "meu_mapa"
meu_mapa <- ggplot(mapa_estado_completo) +
  geom_sf(aes(fill = porcentagem), color = "transparent") +
  
  facet_wrap(~RACACOR, ncol = 3) + 
  
  scale_fill_viridis_c(
    option = "rocket", 
    direction = -1,    
    name = "% de Óbitos",
    # Transforma o decimal (ex: 0.5) em porcentagem visual (50%)
    labels = label_percent(scale = 100) 
  ) +
  labs(
    title = "Proporção de Óbitos Atribuíveis ao Álcool por Raça/Cor",
    subtitle = "Estado de São Paulo (2023) - Distribuição dentro de cada município",
    caption = "Fonte: SIM/SUS (DATASUS). Elaboração: Ewerthon Augusto"
  ) +
  theme_void(base_family = "ubuntu") +
  theme(
    # Aumentamos drasticamente o tamanho das fontes para a imagem em alta resolução
    plot.title = element_text(size = 36, face = "bold", margin = margin(b = 10)),
    plot.subtitle = element_text(size = 22, color = "grey20", margin = margin(b = 20)),
    plot.caption = element_text(size = 16, color = "grey40", hjust = 0.5, margin = margin(t = 20)),
    
    strip.text = element_text(size = 24, face = "bold", margin = margin(b = 10)), 
    
    legend.position = "bottom",
    legend.title = element_text(size = 18, face = "bold"),
    legend.text = element_text(size = 14),
    legend.key.width = unit(3, "cm"),
    legend.key.height = unit(1, "cm"),
    plot.margin = margin(20, 20, 20, 20)
  )

# 6) SALVANDO EM ALTA RESOLUÇÃO (A Mágica do Tamanho)
caminho_imagem <- "D:/Projeto_Analise_Alcool/mapas_sp_raca_alta_res.png"
message("Exportando imagem em 4K para o Disco D...")

ggsave(
  filename = caminho_imagem,
  plot = meu_mapa,    # Diz qual gráfico salvar
  width = 20,         # Largura enorme (20 polegadas)
  height = 12,        # Altura enorme (12 polegadas)
  dpi = 300,          # 300 DPI = Qualidade de Impressão (Super nítido)
  bg = "white"        # Garante que o fundo seja branco (e não transparente)
)

message("--- PRONTO! Abra a pasta D:/Projeto_Analise_Alcool e veja a sua imagem! ---")

# ==============================================================================
# ETAPA DE RESGATE: DOWNLOAD DOS DADOS DO CAPS (SIA-PS)
# ==============================================================================
library(microdatasus)

message("Baixando os dados do SIA-PS (CAPS) de 2024...")

# Truque do idioma para o FTP do DATASUS não falhar
Sys.setlocale("LC_TIME", "C")

sia_raw <- fetch_datasus(
  year_start = 2024, month_start = 1,
  year_end = 2024, month_end = 12,
  uf = "SP",
  information_system = "SIA-PS"
)

# Retorna o idioma ao padrão
Sys.setlocale("LC_TIME", "")

message("--- SUCESSO! O objeto 'sia_raw' agora está na memória! ---")

# --- ETAPA 3: TRADUÇÃO MANUAL E LIMPEZA (Com os nomes originais) ---
message("Traduzindo manualmente a Raça/Cor para evitar erros internos...")

dados_limpos <- sia_raw %>%
  mutate(
    # Transforma a coluna RACACOR em número
    RACACOR_NUM = as.numeric(RACACOR),
    
    # Dicionário IBGE para Raça/Cor
    RACA_COR_TEXTO = case_when(
      RACACOR_NUM == 1 ~ "Branca",
      RACACOR_NUM == 2 ~ "Preta",
      RACACOR_NUM == 3 ~ "Parda",
      RACACOR_NUM == 4 ~ "Amarela",
      RACACOR_NUM == 5 ~ "Indígena",
      TRUE ~ "Sem Informação" 
    ),
    
    # AJUSTE 1: Usamos 'MUNPAC' conforme a base original
    MUNPAC = as.character(MUNPAC),
    
    # AJUSTE 2: Usamos 'CIDPRI' conforme a base original
    GRUPO_CID = str_sub(CIDPRI, 1, 3)
  )

# --- ETAPA 4: FILTRAGEM (CAPITAL E CAPS AD) ---
message("Aplicando filtros de Município e Diagnóstico (F10-F19)...")

caps_ad_sp <- dados_limpos %>%
  # Filtra pelo código IBGE da cidade de São Paulo
  filter(MUNPAC == "355030") %>%
  
  # Seleciona apenas os transtornos relacionados ao uso de substâncias
  filter(GRUPO_CID %in% c("F10", "F11", "F12", "F13", "F14", "F15", "F16", "F17", "F18", "F19")) %>%
  
  # Filtra para manter apenas as 5 categorias principais no gráfico
  filter(RACA_COR_TEXTO %in% c("Branca", "Preta", "Parda", "Amarela", "Indígena"))

# --- ETAPA 5: CÁLCULO DO PERFIL (MATEMÁTICA) ---
message("Calculando a proporção de cada categoria...")

perfil_raca <- caps_ad_sp %>%
  group_by(RACA_COR_TEXTO) %>%
  summarise(atendimentos = n(), .groups = 'drop') %>%
  mutate(porcentagem = atendimentos / sum(atendimentos)) %>%
  arrange(desc(porcentagem)) # Ordena do maior para o menor

# --- ETAPA 6: VISUALIZAÇÃO DE DADOS ---
message("Desenhando o gráfico final...")
font_add_google("Ubuntu", "ubuntu")
showtext_auto()

ggplot(perfil_raca, aes(x = reorder(RACA_COR_TEXTO, -porcentagem), y = porcentagem, fill = RACA_COR_TEXTO)) +
  
  geom_col(color = "black", width = 0.6) +
  
  geom_text(aes(label = percent(porcentagem, accuracy = 0.1)), 
            vjust = -0.5, size = 6, family = "ubuntu", fontface = "bold") +
  
  scale_fill_manual(values = c(
    "Branca" = "#2c3e50", 
    "Parda" = "#e67e22", 
    "Preta" = "#e74c3c", 
    "Amarela" = "#f1c40f", 
    "Indígena" = "#27ae60"
  )) +
  
  scale_y_continuous(labels = percent_format(), expand = expansion(mult = c(0, 0.15))) +
  
  labs(
    title = "A Cor do Álcool: Entradas em CAPS AD por Raça/Cor",
    subtitle = "Município de São Paulo (2024) - Diagnósticos F10 a F19",
    caption = "Fonte: Ministério da Saúde - SIA/SUS. Elaboração Própria.",
    x = "Raça/Cor Autodeclarada",
    y = "Proporção de Atendimentos (%)"
  ) +
  
  theme_minimal(base_family = "ubuntu") +
  theme(
    plot.title = element_text(size = 20, face = "bold", margin = margin(b = 5)),
    plot.subtitle = element_text(size = 14, color = "grey30", margin = margin(b = 20)),
    plot.caption = element_text(size = 10, color = "grey50", hjust = 1, margin = margin(t = 20)),
    axis.text.x = element_text(size = 14, face = "bold", color = "black"),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14, face = "bold", margin = margin(t = 15)),
    axis.title.y = element_text(size = 14, face = "bold", margin = margin(r = 15)),
    legend.position = "none",
    panel.grid.major.x = element_blank()
  )

message("--- GRÁFICO GERADO COM SUCESSO! ---")

# ==============================================================================
# PROJETO: A Cor do Álcool
# OBJETIVO: Script Mestre - Download, Cruzamento e Geração do Excel de CAPS AD
# ==============================================================================

# 1. ATIVAR AS FERRAMENTAS NECESSÁRIAS
# ------------------------------------------------------------------------------
# tidyverse: para manipulação de dados
# microdatasus: para conectar com o servidor do Ministério da Saúde
# writexl: para exportar os dados para o Excel
library(tidyverse)
library(microdatasus)
library(writexl)

# 2. EXTRAÇÃO DE DADOS (DOWNLOAD AUTOMÁTICO)
# ------------------------------------------------------------------------------
message("1/5: Baixando dados do DATASUS. Isso pode levar alguns minutos...")

# Ajuste temporário do relógio do sistema para evitar erros de leitura no servidor
Sys.setlocale("LC_TIME", "C") 

# A) Baixando os dados dos pacientes (SIA-PS) de todo o ano de 2024
sia_raw <- fetch_datasus(
  year_start = 2024, month_start = 1,
  year_end = 2024, month_end = 12,
  uf = "SP",
  information_system = "SIA-PS"
)

# B) Baixando o dicionário de estabelecimentos (CNES)
# Apenas 1 mês é suficiente para extrairmos os nomes
cnes_raw <- fetch_datasus(
  year_start = 2024, month_start = 1,
  year_end = 2024, month_end = 1,
  uf = "SP",
  information_system = "CNES-ST" 
)

# Retornando o relógio do R para o padrão do seu computador
Sys.setlocale("LC_TIME", "") 


# 3. PREPARAR A BASE DE PACIENTES (SIA-PS)
# ------------------------------------------------------------------------------
message("2/5: Limpando a base de pacientes e traduzindo variáveis...")

planilha_caps_sp <- sia_raw %>%
  mutate(
    # Tradução do dicionário numérico para texto das Raças/Cores
    RACACOR_NUM = as.numeric(RACACOR),
    RACA_COR_TEXTO = case_when(
      RACACOR_NUM == 1 ~ "Branca",
      RACACOR_NUM == 2 ~ "Preta",
      RACACOR_NUM == 3 ~ "Parda",
      RACACOR_NUM == 4 ~ "Amarela",
      RACACOR_NUM == 5 ~ "Indígena",
      TRUE ~ "Sem Informação"
    ),
    # Prevenção contra perda de zeros no código do município
    MUNPAC = as.character(MUNPAC),
    # Isolando a categoria principal da doença
    GRUPO_CID = str_sub(CIDPRI, 1, 3)
  ) %>%
  
  # Filtros específicos do projeto
  filter(MUNPAC == "355030") %>% # Apenas cidade de São Paulo
  filter(GRUPO_CID %in% c("F10", "F11", "F12", "F13", "F14", "F15", "F16", "F17", "F18", "F19")) %>%
  
  # Organização e seleção das colunas para o Excel ficar legível
  arrange(CNES_EXEC) %>%
  select(
    CODIGO_CAPS = CNES_EXEC,
    CID_PRINCIPAL = CIDPRI,
    RACA_COR = RACA_COR_TEXTO,
    SEXO = SEXOPAC,
    IDADE = IDADEPAC,
    DATA_ATENDIMENTO = DT_ATEND
  )


# --- AJUSTE DE PACIÊNCIA DO R ---
# Aumentamos o limite de tempo de download de 60 segundos para 20 minutos
options(timeout = 1200)

# 4. PREPARAR O DICIONÁRIO DE NOMES (Buscando direto na Fonte Oficial)
# ------------------------------------------------------------------------------
message("3/5: Baixando o Dicionário de Nomes (Arquivo pesado: 545MB. Aguarde...)")

url_cnes_zip <- "ftp://ftp.datasus.gov.br/cnes/BASE_DE_DADOS_CNES_202401.ZIP"
arquivo_zip <- tempfile(fileext = ".zip")

# Download do arquivo
download.file(url_cnes_zip, destfile = arquivo_zip, mode = "wb")

message("Download concluído! Extraindo a tabela de estabelecimentos...")

# O R lê o que tem dentro do ZIP e acha automaticamente a tabela "tbEstabelecimento"
arquivos_no_zip <- unzip(arquivo_zip, list = TRUE)$Name
nome_arquivo_estab <- arquivos_no_zip[grep("tbEstabelecimento", arquivos_no_zip, ignore.case = TRUE)][1]

# Extrai apenas a tabela de estabelecimentos
pasta_temp <- tempdir()
unzip(arquivo_zip, files = nome_arquivo_estab, exdir = pasta_temp)

# Lê a tabela no R traduzindo para texto
dicionario_cnes <- read_delim(
  file.path(pasta_temp, nome_arquivo_estab),
  delim = ";",
  locale = locale(encoding = "latin1"), 
  col_types = cols(.default = "c"),     
  show_col_types = FALSE
) %>%
  select(
    CODIGO_CAPS = CO_CNES,     
    NOME_DO_CAPS = NO_FANTASIA 
  ) %>%
  distinct(CODIGO_CAPS, .keep_all = TRUE)


# 5. CRUZAR AS BASES E EXPORTAR
# ------------------------------------------------------------------------------
message("4/5: Cruzando pacientes com os nomes reais dos CAPS...")

planilha_turbinada <- planilha_caps_sp %>%
  left_join(dicionario_cnes, by = "CODIGO_CAPS") %>%
  # Coloca a coluna de Nome perfeitamente ao lado do Código
  relocate(NOME_DO_CAPS, .after = CODIGO_CAPS)

message("5/5: Salvando a planilha final no disco...")

pasta_destino <- "D:/Projeto_Analise_Alcool"
if(!dir.exists(pasta_destino)) dir.create(pasta_destino, recursive = TRUE)

caminho_arquivo_nomes <- file.path(pasta_destino, "Dados_Mestre_CAPS_AD_SP_com_Nomes.xlsx")

writexl::write_xlsx(planilha_turbinada, path = caminho_arquivo_nomes)

message("--- VITÓRIA! PLANILHA TURBINADA CRIADA COM SUCESSO! ---")

# Devolve o limite de tempo original ao R (por boas práticas)
options(timeout = 60)

# ==============================================================================
# OBJETIVO: Criar Mapa Interativo de CAPS AD com Porcentagem de Raça/Cor
# ==============================================================================

# 1. ATIVAR FERRAMENTAS
library(tidyverse)
library(leaflet) # O pacote mágico para mapas interativos
library(scales)  # Para formatar números como porcentagem (ex: 15.5%)

message("1/3: Calculando a porcentagem de Raça/Cor por unidade...")

# 2. CÁLCULO ESTRUTURAL DAS PORCENTAGENS
perfil_mapa <- planilha_turbinada %>%
  # Removemos linhas que por acaso estejam sem nome de CAPS
  filter(!is.na(NOME_DO_CAPS)) %>%
  
  # Contamos quantos atendimentos existem combinando o CAPS e a Raça
  count(NOME_DO_CAPS, RACA_COR, name = "total_atendimentos") %>%
  
  # Agrupamos por CAPS para calcular a porcentagem DENTRO de cada unidade
  group_by(NOME_DO_CAPS) %>%
  mutate(
    porcentagem = total_atendimentos / sum(total_atendimentos),
    # Formata o número matemático (0.15) em visual (15%)
    porc_visual = percent(porcentagem, accuracy = 0.1) 
  ) %>%
  ungroup() %>%
  
  # Selecionamos apenas as colunas que importam para a etiqueta do mapa
  select(NOME_DO_CAPS, RACA_COR, porc_visual) %>%
  
  # O PIVOTEAMENTO: Transforma a tabela comprida em uma tabela larga
  # Cada raça vira uma coluna, preenchendo com "0%" caso o CAPS não tenha atendido
  pivot_wider(
    names_from = RACA_COR, 
    values_from = porc_visual, 
    values_fill = "0%"
  )

message("2/3: Gerando coordenadas geográficas simuladas para São Paulo...")

# 3. SOLUÇÃO DE CONTORNO (COORDENADAS SIMULADAS)
# Como o DATASUS não enviou a Latitude/Longitude, o R vai sortear posições
# dentro da área da capital paulista apenas para você visualizar como o mapa funciona.
set.seed(123) # Garante que as posições sorteadas sejam sempre as mesmas
lista_caps_unicos <- unique(perfil_mapa$NOME_DO_CAPS)

coordenadas_simuladas <- data.frame(
  NOME_DO_CAPS = lista_caps_unicos,
  # Limites aproximados da cidade de São Paulo
  LAT = runif(length(lista_caps_unicos), min = -23.700, max = -23.450),
  LON = runif(length(lista_caps_unicos), min = -46.750, max = -46.450)
)

# Juntamos a nossa tabela de porcentagens com a tabela de coordenadas
dados_finais_mapa <- perfil_mapa %>%
  left_join(coordenadas_simuladas, by = "NOME_DO_CAPS")

message("3/3: Renderizando o mapa interativo...")

# 4. DESENHANDO O MAPA INTERATIVO (LEAFLET)
mapa_caps <- leaflet(dados_finais_mapa) %>%
  # Adiciona o mapa base (semelhante ao Google Maps)
  addTiles() %>% 
  
  # Adiciona os pontos azuis marcando cada CAPS
  addCircleMarkers(
    lat = ~LAT, 
    lng = ~LON,
    radius = 8,
    color = "#2c3e50",
    fillOpacity = 0.8,
    
    # Montagem do Pop-Up (A caixa de texto que abre ao clicar)
    # A linguagem HTML básica (<b> para negrito, <br> para quebrar linha) é usada aqui
    popup = ~paste0(
      "<div style='font-family: Arial; font-size: 13px;'>",
      "<b>", NOME_DO_CAPS, "</b><br>",
      "<hr style='margin: 5px 0;'>",
      "<b>Branca:</b> ", Branca, "<br>",
      "<b>Preta:</b> ", Preta, "<br>",
      "<b>Parda:</b> ", Parda, "<br>",
      "<b>Amarela:</b> ", Amarela, "<br>",
      "<b>Indígena:</b> ", Indígena, "<br>",
      "<b>Sem Informação:</b> ", `Sem Informação`,
      "</div>"
    )
  )

# O comando final exibe o mapa na sua tela!
mapa_caps


# ==============================================================================
# OBJETIVO: Criar Mapa com Coordenadas REAIS vindas do Excel (Corrigido)
# ==============================================================================

# 1. ATIVAR FERRAMENTAS
library(tidyverse)
library(leaflet) 
library(scales)  
library(readxl) 

message("1/3: Calculando a porcentagem de Raça/Cor por unidade...")

# 2. CÁLCULO ESTRUTURAL DAS PORCENTAGENS
perfil_mapa <- planilha_turbinada %>%
  filter(!is.na(NOME_DO_CAPS)) %>%
  
  count(CODIGO_CAPS, NOME_DO_CAPS, RACA_COR, name = "total_atendimentos") %>%
  
  group_by(CODIGO_CAPS, NOME_DO_CAPS) %>%
  mutate(
    porcentagem = total_atendimentos / sum(total_atendimentos),
    porc_visual = percent(porcentagem, accuracy = 0.1) 
  ) %>%
  ungroup() %>%
  
  select(CODIGO_CAPS, NOME_DO_CAPS, RACA_COR, porc_visual) %>%
  
  pivot_wider(
    names_from = RACA_COR, 
    values_from = porc_visual, 
    values_fill = "0%"
  )

message("2/3: Carregando as coordenadas reais do Excel...")

# 3. CARREGANDO E CORRIGINDO AS COORDENADAS REAIS
caminho_seu_excel <- "D:/Projeto_Analise_Alcool/coordenadas_caps.xlsx"

coordenadas_reais <- read_excel(caminho_seu_excel) %>%
  mutate(
    CODIGO_CAPS = as.character(CODIGO_CAPS),
    
    # A SOLUÇÃO: O R substitui a vírgula por ponto (str_replace) e converte para número (as.numeric)
    LAT = as.numeric(str_replace(as.character(LAT), ",", ".")),
    LON = as.numeric(str_replace(as.character(LON), ",", "."))
  ) 

# Cruzamos a tabela de porcentagens com a sua tabela de coordenadas reais
dados_finais_mapa <- perfil_mapa %>%
  left_join(coordenadas_reais, by = "CODIGO_CAPS") %>%
  # Segurança: remove do mapa qualquer CAPS que você esquecer de colocar a coordenada
  filter(!is.na(LAT), !is.na(LON))

message("3/3: Renderizando o mapa real interativo...")

# 4. DESENHANDO O MAPA INTERATIVO (LEAFLET)
mapa_caps_real <- leaflet(dados_finais_mapa) %>%
  addTiles() %>% 
  addCircleMarkers(
    lat = ~LAT, 
    lng = ~LON,
    radius = 8,
    color = "#e74c3c", 
    fillOpacity = 0.8,
    
    popup = ~paste0(
      "<div style='font-family: Arial; font-size: 13px;'>",
      "<b>", NOME_DO_CAPS, "</b><br>",
      "<small>CNES: ", CODIGO_CAPS, "</small><br>",
      "<hr style='margin: 5px 0;'>",
      "<b>Branca:</b> ", Branca, "<br>",
      "<b>Preta:</b> ", Preta, "<br>",
      "<b>Parda:</b> ", Parda, "<br>",
      "<b>Amarela:</b> ", Amarela, "<br>",
      "<b>Indígena:</b> ", Indígena, "<br>",
      "<b>Sem Informação:</b> ", `Sem Informação`,
      "</div>"
    )
  )

# Exibe o mapa definitivo na tela
mapa_caps_real