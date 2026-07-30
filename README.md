[README.md](https://github.com/user-attachments/files/30565833/README.md)
# 📊 Projeto: A Cor do Álcool - Análise Epidemiológica e Demográfica

## 📝 Título e Descrição
**A Cor do Álcool** é um projeto de pesquisa acadêmica que investiga o impacto do uso de álcool na saúde pública do Estado e Município de São Paulo, com foco especial nas desigualdades demográficas (Raça/Cor). 

Este repositório contém os scripts em R utilizados para a extração, limpeza, processamento e visualização de dados abertos do Ministério da Saúde (DATASUS). A análise cruza variáveis sociodemográficas com registros de internações hospitalares (SIH-RD), mortalidade (SIM-DO) e atendimentos psicossociais (SIA-PS nos CAPS AD).

## 📦 Instalação de Dependências
Para executar os scripts, é necessário ter o R e o RStudio instalados. O código foi desenhado para instalar automaticamente os pacotes ausentes na primeira execução, mas aqui estão as dependências principais:

**Pacotes Base e Manipulação de Dados:**
- `tidyverse` (inclui `dplyr`, `stringr`, `readr`, etc.)
- `lubridate` (manipulação de datas)
- `writexl` e `readxl` (leitura e exportação de planilhas Excel)

**Coleta de Dados Abertos:**
- `microdatasus` (API não oficial para o FTP do DATASUS)
- `geobr` (malhas territoriais do IBGE)

**Análise Estatística e Espacial:**
- `survival` e `ggsurvfit` (análise de sobrevivência de Kaplan-Meier)
- `sf` e `spdep` (manipulação de shapefiles e dados espaciais)

**Visualização de Dados e Mapas:**
- `ggplot2` (integrado ao tidyverse)
- `leaflet` (mapas interativos HTML)
- `scales` e `showtext` (formatação de eixos e fontes personalizadas)

## 🚀 Como Executar
O pipeline de dados é dividido em etapas modulares. Recomenda-se rodar o script sequencialmente:

1. **Configuração do Diretório:** O script está configurado para salvar os dados brutos e processados no diretório `D:/Projeto_Analise_Alcool`. Certifique-se de que o disco D possui espaço livre (os arquivos do SIM e SIA podem ser grandes) ou altere a variável `caminho_projeto` no início do código.
2. **Setup Inicial:** Execute as **ETAPAS 1 e 2** para garantir que todos os pacotes estejam instalados e o diretório de trabalho (`setwd`) esteja correto.
3. **Módulos Independentes:** Você pode rodar blocos específicos de acordo com o seu objetivo:
   - *Módulo SIH:* Para análise de sobrevivência hospitalar.
   - *Módulo SIM:* Para mapas coropléticos de óbitos no Estado de SP.
   - *Módulo SIA-PS:* Para o mapeamento interativo dos CAPS AD na capital.

## 💡 Exemplos Práticos
O script gera três grandes produtos analíticos:

- **Gráfico de Sobrevivência (Kaplan-Meier):** Compara o tempo de permanência e a probabilidade de sobrevivência de pacientes internados por transtornos relacionados ao álcool em SP, contrastando o período da Pandemia (2020-2021) com o Pós-Pandemia (2022-2023).
- **Mapas de Mortalidade por Raça/Cor:** Gera mapas estáticos em alta resolução (4K) cruzando as malhas municipais do IBGE com a proporção de óbitos 100% atribuíveis ao álcool (CIDs F10, X45, X65, K70) agrupados por raça/cor.
- **Mapa Interativo (Leaflet) dos CAPS AD:** Cria um mapa navegável da cidade de São Paulo apontando a localização das unidades do CAPS. Ao clicar nas unidades, um *pop-up* revela a porcentagem de pacientes atendidos por categoria de raça/cor.

## ⚠️ Troubleshooting (Solução de Problemas)
- **Erro de Timeout no Download:** Arquivos do DATASUS e IBGE são pesados. O script já inclui `options(timeout = 1200)` para estender o tempo limite de download para 20 minutos. Se sua internet oscilar, execute a linha de download novamente.
- **Erro de Conexão no FTP do DATASUS (SIA-PS):** Problemas de codificação de data no servidor ftp podem bloquear o download. O script utiliza o truque `Sys.setlocale("LC_TIME", "C")` antes de chamar o `fetch_datasus()` para contornar essa falha comum.
- **Coordenadas Não Renderizam no Leaflet:** Se as latitudes e longitudes importadas do Excel vierem com vírgula em vez de ponto (padrão brasileiro), o R não as reconhecerá como numéricas. O script usa `str_replace()` para corrigir isso automaticamente na leitura.
- **Limites de Memória (RAM):** O arquivo de mortalidade geral `sim23to25_bruto` excede 1 milhão de linhas. Utilize o bloco que exporta via `.csv` (`readr::write_csv`) caso o `writexl` apresente falhas de memória (`memory exhausted`).

## ✍️ Autor e Data
- **Autor:** Ewerthon
- **Projeto:** A Cor do Álcool
- **Data da Última Atualização:** Julho de 2026
