# Mapas com dados abertos da E-REDES

Doze curiosidades sobre a eletricidade em Portugal continental, em mapas e gráficos feitos com R. Cruzam os dados abertos da E-REDES com os Censos 2021 (INE) e com os limites oficiais das freguesias (DGT).

| | |
|---|---|
| ![Pessoas e autoconsumo](figuras/post1_1_relevo.jpg) | ![Crescimento do autoconsumo](figuras/post2_1_relevo.jpg) |
| **1. Onde vive a gente e onde está o autoconsumo**<br>Metade da população vive em 2,7 % do território. Aí estão só 28 % das instalações.<br>[HTML](relatorios/1_populacao_e_autoconsumo.html) · [PDF](relatorios/1_populacao_e_autoconsumo.pdf) · [qmd](relatorios/1_populacao_e_autoconsumo.qmd) | **2. Onde o autoconsumo mais cresceu**<br>De 132 mil para 301 mil instalações em menos de quatro anos.<br>[HTML](relatorios/2_crescimento_do_autoconsumo.html) · [PDF](relatorios/2_crescimento_do_autoconsumo.pdf) · [qmd](relatorios/2_crescimento_do_autoconsumo.qmd) |
| ![Carros elétricos e painéis](figuras/post3_1_relevo.jpg) | ![Só postes](figuras/post4_1_postes.png) |
| **3. Carros elétricos e painéis: dois mapas diferentes**<br>Entre concelhos, as duas taxas não andam juntas.<br>[HTML](relatorios/3_carros_eletricos_e_autoconsumo.html) · [PDF](relatorios/3_carros_eletricos_e_autoconsumo.pdf) · [qmd](relatorios/3_carros_eletricos_e_autoconsumo.qmd) | **4. Portugal desenhado pelos postes**<br>Quase três milhões de apoios de baixa tensão, e mais nada.<br>[HTML](relatorios/4_portugal_desenhado_por_postes.html) · [PDF](relatorios/4_portugal_desenhado_por_postes.pdf) · [qmd](relatorios/4_portugal_desenhado_por_postes.qmd) |
| ![A noite de Natal](figuras/post5_1_noite_de_natal.png) | ![Lâmpadas de sódio](figuras/post6_1_relevo.jpg) |
| **5. A noite de Natal, vista pela rede elétrica**<br>O pico chega uma hora mais cedo e a rede adormece mais tarde.<br>[HTML](relatorios/5_noite_de_natal.html) · [PDF](relatorios/5_noite_de_natal.pdf) · [qmd](relatorios/5_noite_de_natal.qmd) | **6. Onde a noite ainda é cor de laranja**<br>Meio milhão de luminárias ainda não são LED. Em 719 freguesias há mais candeeiros do que pessoas.<br>[HTML](relatorios/6_candeeiros_led_e_sodio.html) · [PDF](relatorios/6_candeeiros_led_e_sodio.pdf) · [qmd](relatorios/6_candeeiros_led_e_sodio.qmd) |
| ![O apagão](figuras/post7_1_relevo.jpg) | ![Agosto nas aldeias](figuras/post8_1_mapa.png) |
| **7. O dia em que o consumo caiu a pique**<br>O apagão de 28 de abril de 2025, de 15 em 15 minutos.<br>[HTML](relatorios/7_apagao.html) · [PDF](relatorios/7_apagao.pdf) · [qmd](relatorios/7_apagao.qmd) | **8. Em agosto, a eletricidade também vai à terra**<br>Onde o consumo sobe em agosto, freguesia a freguesia.<br>[HTML](relatorios/8_agosto_nas_aldeias.html) · [PDF](relatorios/8_agosto_nas_aldeias.pdf) · [qmd](relatorios/8_agosto_nas_aldeias.qmd) |
| ![O Piódão em pontos](figuras/post9_1_piodao.png) | ![Lareiras](figuras/post10_1_relevo.jpg) |
| **9. Mais contratos de luz do que pessoas**<br>Acontece em 334 freguesias. Em 268 há também mais postes e mais candeeiros.<br>[HTML](relatorios/9_mais_contratos_do_que_pessoas.html) · [PDF](relatorios/9_mais_contratos_do_que_pessoas.pdf) · [qmd](relatorios/9_mais_contratos_do_que_pessoas.qmd) | **10. Onde a casa ainda se aquece à lareira**<br>É o aquecimento de mais de metade das casas em 1108 freguesias.<br>[HTML](relatorios/10_aquecer_a_lareira.html) · [PDF](relatorios/10_aquecer_a_lareira.pdf) · [qmd](relatorios/10_aquecer_a_lareira.qmd) |
| ![Energia renovável](figuras/post11_1_relevo.jpg) | ![Minutos sem luz](figuras/post12_1_mapa.png) |
| **11. Concelhos que injetam mais eletricidade do que consomem**<br>São 105. Três deles injetam mais do que Lisboa e Porto consomem.<br>[HTML](relatorios/11_mais_eletricidade_do_que_consomem.html) · [PDF](relatorios/11_mais_eletricidade_do_que_consomem.pdf) · [qmd](relatorios/11_mais_eletricidade_do_que_consomem.qmd) | **12. Minutos sem luz**<br>Quanto tempo falha a luz por ano, concelho a concelho. A Guarda fica abaixo de Lisboa.<br>[HTML](relatorios/12_minutos_sem_luz.html) · [PDF](relatorios/12_minutos_sem_luz.pdf) · [qmd](relatorios/12_minutos_sem_luz.qmd) |

O GitHub mostra o código dos ficheiros HTML, não a página. Para os ver, descarregar e abrir no navegador, ou ler o PDF.

## O que está em cada pasta

| Pasta ou ficheiro | Conteúdo |
|---|---|
| `analise_completa.R` | A análise toda num só ficheiro, que corre sozinho numa pasta vazia |
| `R/` | Os mesmos passos, em ficheiros separados: recolha, preparação e um por post |
| `relatorios/` | Doze documentos Quarto, com HTML e PDF |
| `figuras/` | As imagens dos posts, em formato vertical (2160 × 2700) |
| `dados/tratados/` | Tabelas por freguesia e por concelho, consumo nacional de 15 em 15 minutos, limites simplificados e matrizes dos relevos |
| `dados/dicionario.csv` | O significado, a unidade e a fonte de cada coluna das tabelas tratadas |
| `dados/registo_recolha.csv` | Um registo por ficheiro descarregado: endereço, data, bytes, SHA-256 e licença |
| `dados/fontes.csv` | As fontes, a cobertura, as transformações e a citação de cada uma |
| `dados/validacao.csv` | Os testes aos dados, com o valor obtido e o esperado |

Os dados brutos (cerca de 450 MB) não estão no repositório. O script de recolha volta a descarregá-los.

## Como refazer

Com R 4.5 ou posterior e o [Quarto](https://quarto.org), a partir desta pasta:

```r
install.packages("renv"); renv::restore()     # pacotes nas versões usadas
source("R/01_recolher.R", encoding = "UTF-8") # descarrega os dados brutos
source("R/02_preparar.R", encoding = "UTF-8") # junta, valida e grava dados/tratados
```

Depois, no terminal, `quarto render` faz as figuras e os doze relatórios em HTML e PDF.

Para refazer só as figuras e os relatórios, basta o último passo, porque os dados tratados já cá estão. Os relevos em 3D são a parte lenta (uns minutos cada um). Ficam guardados em `figuras/_relevo_post*.png` e só voltam a ser feitos se esses ficheiros faltarem ou com `MAPAS_REFAZER_3D=sim`.

A E-REDES atualiza o consumo nacional todos os dias. Para juntar só os dias novos, por exemplo os do próximo Natal, correr `Sys.setenv(MAPAS_ATUALIZAR = "consumo-total-nacional")` antes da recolha e da preparação. O relatório 5 passa a incluir os anos novos sozinho.

## Decisões que mudam os resultados

- **Freguesias de 2025.** A Lei n.º 25-A/2025 repôs freguesias agregadas em 2013. A E-REDES passou os dados para os códigos novos entre maio e setembro de 2026, mas os Censos 2021 usam os antigos. A população foi somada de novo, a partir das subsecções do INE, dentro dos limites da CAOP 2025. As comparações no tempo são por concelho.
- **Outros distribuidores.** Em 19 freguesias a E-REDES tem menos de 0,4 contratos por alojamento, contando todos os tipos de instalação, sinal de que a baixa tensão é de outra entidade. Ficam a cinzento e fora das taxas.
- **População.** Vem dos Censos 2021 e não do [GPW v4 da NASA](https://www.earthdata.nasa.gov/data/projects/gpw), cuja estimativa de 2020 é extrapolada da ronda de censos de 2010.
- **Pontos de ligação para carros.** São ligações à rede para postos de carregamento, não uma contagem de carregadores. A potência não foi usada, porque o campo não parece ser um total.
- **Hora do consumo.** No consumo de 15 em 15 minutos, a hora é a legal e marca o fim de cada quarto de hora. Confirmou-se com o apagão de 28 de abril de 2025.
- **Luminárias.** O peso do LED e do sódio é sobre as luminárias com tecnologia registada. Onde mais de um quarto está em «Outros/Não definido», como em Lisboa e em Oeiras, não se calcula.
- **Agosto.** O consumo diário de agosto compara-se com a média de julho e setembro. Usa-se a mediana de 2021 a 2025 e a divisão de freguesias dos Censos 2021.
- **Lareira.** Junta a lareira aberta e a que tem recuperador de calor, como o INE. Os Censos 2021 não dizem o que se queima, e não se comparam com os de 2011, porque a pergunta mudou.
- **Energia injetada.** É a que entra nas redes de distribuição e de transporte, no concelho do ponto de injeção, e inclui a das centrais com bombagem. O consumo junta todos os níveis de tensão.
- **Minutos sem luz.** Usa-se a mediana de 12 anos. Os indicadores não contam os eventos que a ERSE classifica como excecionais, como o apagão de 28 de abril de 2025.

## Fontes e licenças dos dados

- E-REDES - Distribuição de Eletricidade, [Portal Open Data E-REDES](https://e-redes.opendatasoft.com/), CC BY 4.0. Acedido em 22 e 23/12/2026. A E-REDES pede que se use #PortalOpenData_E_REDES nas redes sociais.
- Direção-Geral do Território, [CAOP 2025](https://dados.gov.pt/pt/datasets/60d2014a0781901deb63323f/), CC BY 4.0, via dados.gov.pt.
- Instituto Nacional de Estatística, Censos 2021, [BGRI e grelha de 1 km](https://mapas.ine.pt/), e indicadores [0011526](https://www.ine.pt/bddXplorer/htdocs/minfo.jsp?var_cd=0011526&lingua=PT) e [0006297](https://www.ine.pt/bddXplorer/htdocs/minfo.jsp?var_cd=0006297&lingua=PT) (aquecimento, Censos 2021 e 2011).
- ERSE, [Relatório da Qualidade de Serviço Técnica do Setor Elétrico, 2025](https://www.erse.pt/media/nb0pw52j/relat%C3%B3rio-qst-eletricidade_2025.pdf), e APREN, [Anuário 2026](https://www.apren.pt/wp-content/uploads/2026/07/APREN_2026_GrandesHidricas.pdf), para confrontar valores.

As tabelas de `dados/tratados/` derivam destas fontes. Quem as usar deve citar as fontes originais.

## Autor

Tiago L. Afonso, Universidade da Beira Interior. ORCID [0000-0002-6120-0634](https://orcid.org/0000-0002-6120-0634).
