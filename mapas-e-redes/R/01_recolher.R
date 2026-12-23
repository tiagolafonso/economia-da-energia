# 01_recolher.R
# Descarrega os dados de origem e regista cada ficheiro em dados/registo_recolha.csv
# (endereço, data de acesso, bytes, SHA-256, edição e licença).
# Só volta a descarregar o que faltar. Para refazer a recolha toda: MAPAS_ATUALIZAR=sim
# Para refazer só um conjunto, escrever o identificador: MAPAS_ATUALIZAR=consumo-total-nacional

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
})

dir_brutos <- Sys.getenv("MAPAS_BRUTOS", "dados/brutos")
ficheiro_registo <- "dados/registo_recolha.csv"
atualizar <- strsplit(tolower(Sys.getenv("MAPAS_ATUALIZAR", "nao")), ",")[[1]]
refazer <- function(ficheiro) "sim" %in% atualizar || any(vapply(atualizar, grepl, logical(1), x = ficheiro, fixed = TRUE))
dir.create(dir_brutos, recursive = TRUE, showWarnings = FALSE)

ods <- "https://e-redes.opendatasoft.com/api/explore/v2.1/catalog/datasets"

# Conjuntos da E-REDES. `filtro` fica vazio quando se quer o conjunto inteiro.
eredes <- tibble::tribble(
  ~conjunto,                              ~filtro,             ~descricao,
  "8-total-upac-mensal",                  "",                  "Unidades de produção para autoconsumo, por mês e freguesia",
  "postos_carregamento_ves",              "",                  "Pontos de ligação para carregamento de veículos elétricos, por trimestre e freguesia",
  "postos-transformacao-distribuicao",    "",                  "Postos de transformação de distribuição, com coordenadas",
  "apoios-baixa-tensao",                  "",                  "Apoios (postes) da rede de baixa tensão, com coordenadas",
  "20-caracterizacao-pes-contrato-ativo", "ultimo_mes",        "Pontos de entrega com contrato ativo, por freguesia (só o último mês)",
  "cadastro_iluminacao_publica",          "",                  "Luminárias de iluminação pública, por freguesia e tipo de lâmpada",
  "consumo-total-nacional",               "",                  "Consumo nacional de 15 em 15 minutos, por nível de tensão",
  "3-consumos-faturados-por-municipio-ultimos-10-anos", "",    "Consumo mensal por freguesia e nível de tensão",
  "21-contadores-de-energia",             "",                  "Contratos ativos com e sem contador inteligente, por mês e freguesia",
  "dataset36_energia_injectada_rede",     "",                  "Energia renovável injetada na rede, por mês, concelho e nível de tensão",
  "12-continuidade-de-servico-indicadores-gerais-de-continuidade-de-servico", "", "Número e duração das interrupções, por ano e concelho"
)

# Fora da E-REDES. `ficheiro` só se preenche quando o endereço não acaba no nome de um ficheiro.
ine_api <- "https://www.ine.pt/ine/json_indicador/pindica.jsp?op=2&lang=PT&varcd="
outros <- tibble::tribble(
  ~fonte, ~conjunto, ~url, ~licenca, ~descricao, ~ficheiro,
  "DGT", "CAOP 2025, continente",
  "https://geo2.dgterritorio.gov.pt/caop/CAOP_Continente_2025-gpkg.zip", "CC BY 4.0",
  "Limites oficiais de freguesias, concelhos e distritos", "",
  "INE", "BGRI 2021, continente",
  "https://mapas.ine.pt/download/filesGPG/2021/BGRI21_CONT.zip", "INE, reutilização com citação da fonte",
  "Censos 2021 por subsecção estatística", "",
  "INE", "Grelha 1 km Censos 2021, continente",
  "https://mapas.ine.pt/download/filesGPG/2021grid/GRID1K21_CONT.zip", "INE, reutilização com citação da fonte",
  "Censos 2021 por quadrícula de 1 km", "",
  "INE", "Indicador 0011526, Censos 2021",
  paste0(ine_api, "0011526&Dim1=S7A2021"), "INE, reutilização com citação da fonte",
  "Alojamentos de residência habitual por tipo de aquecimento mais usado", "ine_0011526_aquecimento_2021.json",
  "INE", "Indicador 0006297, Censos 2011",
  paste0(ine_api, "0006297&Dim1=S7A2011&Dim2=1"), "INE, reutilização com citação da fonte",
  "Alojamentos de residência habitual por tipo de aquecimento e fonte de energia, continente", "ine_0006297_aquecimento_2011.json"
)

ler_registo <- function() {
  if (!file.exists(ficheiro_registo)) return(NULL)
  utils::read.csv(ficheiro_registo, colClasses = "character", encoding = "UTF-8")
}

registar <- function(linha) {
  antigo <- ler_registo()
  if (!is.null(antigo)) antigo <- antigo[antigo$ficheiro != linha$ficheiro, , drop = FALSE]
  novo <- rbind(antigo, as.data.frame(lapply(linha, as.character)))
  novo <- novo[order(novo$fonte, novo$conjunto), ]
  utils::write.csv(novo, ficheiro_registo, row.names = FALSE, fileEncoding = "UTF-8")
}

descarregar <- function(url, ficheiro, fonte, conjunto, descricao, licenca, edicao = "", filtro = "") {
  destino <- file.path(dir_brutos, ficheiro)
  if (file.exists(destino) && !refazer(ficheiro)) {
    message("já existe: ", ficheiro)
    return(invisible(destino))
  }
  message("a descarregar: ", ficheiro)
  provisorio <- paste0(destino, ".parcial")
  resposta <- request(url) |>
    req_user_agent("mapas-e-redes (https://github.com/tiagolafonso/economia-da-energia)") |>
    req_timeout(1800) |>
    req_retry(max_tries = 4, backoff = \(i) 5 * i) |>
    req_perform(path = provisorio)
  if (file.size(provisorio) < 1000) stop("resposta demasiado pequena: ", url)
  file.rename(provisorio, destino)
  registar(list(
    fonte = fonte, conjunto = conjunto, descricao = descricao, ficheiro = ficheiro, url = url,
    filtro = filtro, edicao = edicao,
    acedido_em = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), http = resp_status(resposta),
    bytes = file.size(destino), sha256 = unname(tools::sha256sum(destino)), licenca = licenca))
  Sys.sleep(0.25)
  invisible(destino)
}

metadados_ods <- function(id) {
  request(ods) |> req_url_path_append(id) |> req_url_query(lang = "pt") |>
    req_retry(max_tries = 4) |> req_perform() |> resp_body_string(encoding = "UTF-8") |>
    fromJSON(simplifyVector = FALSE)
}

for (i in seq_len(nrow(eredes))) {
  id <- eredes$conjunto[i]
  meta <- metadados_ods(id)$metas$default
  filtro <- ""
  if (eredes$filtro[i] == "ultimo_mes") {
    m <- request(ods) |> req_url_path_append(id, "records") |>
      req_url_query(select = "max(data) as m", limit = 1) |> req_perform() |> resp_body_json()
    filtro <- sprintf("data=date'%s'", substr(m$results[[1]]$m, 1, 10))
  }
  url <- request(ods) |> req_url_path_append(id, "exports", "parquet") |>
    req_url_query(lang = "pt", where = if (nzchar(filtro)) filtro) |> (\(r) r$url)()
  descarregar(url, paste0("eredes_", id, ".parquet"), "E-REDES", meta$title, eredes$descricao[i],
              meta$license, edicao = substr(meta$modified, 1, 10), filtro = filtro)
}

for (i in seq_len(nrow(outros))) {
  o <- outros[i, ]
  descarregar(o$url, if (nzchar(o$ficheiro)) o$ficheiro else basename(o$url), o$fonte, o$conjunto, o$descricao, o$licenca)
}

message("Registo em ", ficheiro_registo)
