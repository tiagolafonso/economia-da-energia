# analise_completa.R
# Mapas com dados abertos da E-REDES: recolha, preparação, validação e figuras, num só ficheiro.
# Tiago L. Afonso, https://github.com/tiagolafonso/economia-da-energia
#
# Como correr: pôr este ficheiro numa pasta vazia, fazer dela a pasta de trabalho e correr tudo.
# Descarrega cerca de 450 MB para dados/brutos e grava as figuras em figuras/.
# Os relevos em 3D são a parte lenta. Para um ensaio rápido: Sys.setenv(MAPAS_AMOSTRAS = "16")
#
# Ficheiro gerado por R/99_montar_script_unico.R. Alterar os ficheiros da pasta R/, não este.

pacotes <- c("dplyr", "forcats", "ggplot2", "ggrepel", "httr2", "jsonlite", "knitr", "magick",
             "nanoparquet", "patchwork", "ragg", "rayshader", "readr", "rmapshaper", "sf", "spdep",
             "systemfonts", "terra", "tibble", "tidyr")
em_falta <- setdiff(pacotes, rownames(installed.packages()))
if (length(em_falta)) stop("Instalar primeiro: install.packages(c(", paste0('"', em_falta, '"', collapse = ", "), "))")
dir.create("dados", showWarnings = FALSE)

################################################################################################
# Estilo e funções comuns
################################################################################################

# Estilo, formatação e funções comuns às figuras. Corre-se a partir da pasta mapas-e-redes.

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(sf); library(patchwork)
})
sf_use_s2(FALSE)
options(scipen = 99)
dir.create("figuras", showWarnings = FALSE)
dir.create("fontes", showWarnings = FALSE)

# Letra ------------------------------------------------------------------------------------
suppressMessages(systemfonts::require_font("Barlow", fallback = "sans", dir = "fontes", verbose = FALSE))
if (!"Barlow Semi" %in% systemfonts::registry_fonts()$family) {
  systemfonts::register_variant("Barlow Semi", family = "Barlow", weight = c("semibold", "bold"))
}
letra <- "Barlow"
letra_forte <- "Barlow Semi"

# Números à portuguesa: vírgula decimal, espaço nos milhares a partir de cinco algarismos --
n_pt <- function(x, casas = 0) {
  um <- function(x, casas) {
    if (is.na(x)) return(NA_character_)
    formatC(round(x, casas), format = "f", digits = casas, decimal.mark = ",",
            big.mark = if (abs(x) >= 1e4) "\u00a0" else "")
  }
  s <- mapply(um, x, casas, USE.NAMES = FALSE)
  sub("^-", "\u2212", s)
}
pct <- function(x, casas = 0) paste0(n_pt(100 * x, casas), "\u00a0%")
enumerar <- function(x) if (length(x) < 2) paste(x) else paste(paste(head(x, -1), collapse = ", "), "e", tail(x, 1))

# Cores ------------------------------------------------------------------------------------
# Uma cor por assunto, igual em todas as figuras: pessoas a azul, autoconsumo a laranja,
# carregamento de carros a verde-água. As rampas têm uma só matiz, do claro para o escuro.
cor <- c(pessoas = "#257de0", autoconsumo = "#f47230", carros = "#00b894")
rampa <- list(
  pessoas     = c("#d9eafc", "#b6d5f8", "#84b9f3", "#519ced", "#257de0", "#1757ac", "#0e3d7e"),
  autoconsumo = c("#fdeadf", "#fbcdb2", "#f9a77c", "#f47230", "#d2561a", "#a43f0d", "#6f2906"),
  carros      = c("#d8f5ee", "#a5e7d7", "#62d3ba", "#00b894", "#009377", "#006d58", "#00483a")
)
tinta <- "#191919"; tinta_2 <- "#5e5e5e"; fundo <- "#ffffff"; cinza_mapa <- "#d9d9d9"; linha <- "#e4e4e4"

# Autoria e fontes no rodapé de cada imagem ------------------------------------------------
autoria <- "Tiago L. Afonso  |  github.com/tiagolafonso/economia-da-energia"
rodape <- function(fontes, nota = NULL) paste(c(nota, paste0("Dados: ", fontes, "."), autoria), collapse = "\n")
fonte_upac <- "E-REDES (autoconsumo, nov. 2026)"
fonte_ve   <- "E-REDES (3.\u00ba trimestre de 2026)"
fonte_ine  <- "INE (Censos 2021)"
fonte_dgt  <- "DGT (CAOP 2025)"

# Temas ------------------------------------------------------------------------------------
tema_base <- function(fundo_cor = fundo, texto = tinta, texto_2 = tinta_2) {
  theme_void(base_family = letra, base_size = 10) +
    theme(
      plot.background = element_rect(fill = fundo_cor, colour = NA),
      plot.title = element_text(family = letra_forte, size = 19, colour = texto, hjust = 0,
                                lineheight = 1.02, margin = margin(b = 5)),
      plot.subtitle = element_text(size = 11, colour = texto_2, hjust = 0, lineheight = 1.12,
                                   margin = margin(b = 8)),
      plot.caption = element_text(size = 8, colour = texto_2, hjust = 0, lineheight = 1.2,
                                  margin = margin(t = 8)),
      plot.title.position = "plot", plot.caption.position = "plot",
      plot.margin = margin(16, 18, 12, 18),
      legend.title = element_text(size = 9.5, colour = texto), legend.text = element_text(size = 9, colour = texto_2)
    )
}
tema_grafico <- function() {
  tema_base() + theme(
    axis.text = element_text(size = 9.5, colour = tinta_2),
    axis.title.x = element_text(size = 10, colour = tinta_2, margin = margin(t = 6)),
    axis.title.y = element_text(size = 10, colour = tinta_2, angle = 90, margin = margin(r = 6)),
    panel.grid.major = element_line(colour = linha, linewidth = 0.3),
    strip.text = element_text(family = letra_forte, size = 11.5, colour = tinta, hjust = 0,
                              margin = margin(b = 6)))
}

# Versão escura, para os temas da noite
noite <- "#0b0f14"; claro <- "#f3efe6"; claro_2 <- "#a9b0b8"; linha_noite <- "#232c36"; ouro <- "#ffcf5c"; gelo <- "#6fb1e8"
tema_noite <- function() {
  tema_base(noite, claro, claro_2) +
    theme(legend.title = element_text(colour = claro), legend.text = element_text(colour = claro_2))
}
tema_noite_grafico <- function() {
  tema_noite() + theme(
    axis.text = element_text(size = 9.5, colour = claro_2),
    axis.title.x = element_text(size = 10, colour = claro_2, margin = margin(t = 6)),
    axis.title.y = element_text(size = 10, colour = claro_2, angle = 90, margin = margin(r = 6)),
    panel.grid.major = element_line(colour = linha_noite, linewidth = 0.3),
    strip.text = element_text(family = letra_forte, size = 11.5, colour = claro, hjust = 0, margin = margin(b = 6)))
}

# Gravação: 2160 x 2700 píxeis (4:5), o formato vertical do LinkedIn ------------------------
largura <- 5.4; altura <- 6.75; ppp <- 400
mostrar <- function(ficheiro) {
  if (!isTRUE(getOption("knitr.in.progress"))) return(invisible(ficheiro))
  # Nos relatórios entra uma cópia mais leve (1300 píxeis de largura), em relatorios/img
  dir.create("relatorios/img", showWarnings = FALSE)
  magick::image_read(ficheiro) |> magick::image_resize("1300x") |>
    magick::image_write(file.path("relatorios/img", basename(ficheiro)), quality = 88)
  knitr::include_graphics(file.path("img", basename(ficheiro)), error = FALSE)
}
guardar <- function(p, nome, w = largura, h = altura) {
  destino <- file.path("figuras", nome)
  tela <- p$theme$plot.background$fill
  if (is.null(tela)) tela <- fundo
  if (grepl("\\.jpg$", nome)) {
    ragg::agg_jpeg(destino, width = w, height = h, units = "in", res = ppp, quality = 93, background = tela)
  } else {
    ragg::agg_png(destino, width = w, height = h, units = "in", res = ppp, background = tela)
  }
  print(p)
  dev.off()
  mostrar(destino)
}

# Leitura das tabelas preparadas -----------------------------------------------------------
ler_tratado <- function(nome) {
  readr::read_csv(file.path("dados/tratados", nome), show_col_types = FALSE, progress = FALSE,
                  col_types = readr::cols(.default = readr::col_guess()),
                  locale = readr::locale(encoding = "UTF-8")) |>
    mutate(across(any_of(c("dtmnfr", "dtmnfr21")), \(x) formatC(as.character(x), width = 6, flag = "0")),
           across(any_of("dtmn"), \(x) formatC(as.character(x), width = 4, flag = "0")))
}
# Consumo nacional: kWh em cada quarto de hora passam a MW médios. `q` é o número do quarto de
# hora (0 a 95); a hora extra do dia em que o relógio atrasa fica de fora.
ler_carga <- function() {
  nanoparquet::read_parquet("dados/tratados/consumo_nacional_15min.parquet") |> as_tibble() |>
    mutate(q = as.integer(substr(hora, 1, 2)) * 4L + as.integer(substr(hora, 4, 5)) %/% 15L,
           dia_semana = as.POSIXlt(data)$wday, ano = as.integer(format(data, "%Y")),
           mes = as.integer(format(data, "%m")), dia = as.integer(format(data, "%d")),
           across(c(bt, mt, at, mat, total), \(x) 4 * x / 1000)) |>
    filter(q < 96)
}
hora_q <- function(q) sprintf("%02d:%02d", (q %/% 4) %% 24, (q %% 4) * 15)
ler_limites <- function(camada) st_read("dados/tratados/limites.gpkg", camada, quiet = TRUE)

# Relevo em 3D com o rayshader -------------------------------------------------------------
# `z` é uma matriz de alturas (linhas: oeste para este; colunas: norte para sul; NA fora do
# mapa) e `cores` uma matriz de cores igual. `exagero` é a altura máxima, em células.
# Devolve um PNG de fundo transparente, que depois se compõe com o texto em ggplot2.
matriz_mapa <- function(r) t(terra::as.matrix(r, wide = TRUE))
aparar <- function(m, dentro) m[which(rowSums(dentro) > 0), which(colSums(dentro) > 0)]
relevo_3d <- function(z, cores, ficheiro, exagero = 300, theta = 0, phi = 45, zoom = 0.75,
                      w = 2160, h = 2700, amostras = as.integer(Sys.getenv("MAPAS_AMOSTRAS", "200")), luz_dir = 300, luz_alt = 40,
                      luz_int = 280, ambiente = "#858585") {
  options(rgl.useNULL = TRUE)
  suppressPackageStartupMessages(library(rayshader))
  rgb <- grDevices::col2rgb(ifelse(is.na(cores), "#ffffff", cores)) / 255
  textura <- array(0, dim = c(ncol(z), nrow(z), 3))
  for (k in 1:3) textura[, , k] <- t(matrix(rgb[k, ], nrow = nrow(z)))
  alturas <- z / max(z, na.rm = TRUE) * exagero
  plot_3d(textura, alturas, zscale = 1, solid = FALSE, shadow = FALSE, background = "white",
          theta = theta, phi = phi, zoom = zoom, fov = 0, windowsize = c(w, h) / 4)
  render_highquality(ficheiro, samples = amostras, width = w, height = h, interactive = FALSE,
                     lightdirection = luz_dir, lightaltitude = luz_alt, lightintensity = luz_int,
                     lightcolor = "white", ambient_light = TRUE, backgroundhigh = ambiente,
                     backgroundlow = ambiente, transparent_background = TRUE, clear = TRUE)
  invisible(ficheiro)
}
# Tela em branco de 5,4 x 6,75 com a imagem 3D por baixo do texto (coordenadas de 0 a 1)
tela_3d <- function(ficheiro, fundo_cor = fundo, sobe = 0) {
  img <- magick::image_read(ficheiro)
  ggplot() + annotation_raster(as.raster(img), 0, 1, sobe, 1 + sobe, interpolate = TRUE) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    theme_void() + theme(plot.background = element_rect(fill = fundo_cor, colour = NA),
                         plot.margin = margin(0, 0, 0, 0))
}
texto <- function(x, y, rotulo, tamanho = 10, cor = tinta, familia = letra, h = 0, v = 1, entre = 1.1) {
  annotate("text", x = x, y = y, label = rotulo, size = tamanho / .pt, colour = cor,
           family = familia, hjust = h, vjust = v, lineheight = entre)
}

################################################################################################
# Recolha dos dados
################################################################################################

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
  "3-consumos-faturados-por-municipio-ultimos-10-anos", "",    "Consumo mensal por freguesia e nível de tensão"
)

outros <- tibble::tribble(
  ~fonte, ~conjunto, ~url, ~licenca, ~descricao,
  "DGT", "CAOP 2025, continente",
  "https://geo2.dgterritorio.gov.pt/caop/CAOP_Continente_2025-gpkg.zip", "CC BY 4.0",
  "Limites oficiais de freguesias, concelhos e distritos",
  "INE", "BGRI 2021, continente",
  "https://mapas.ine.pt/download/filesGPG/2021/BGRI21_CONT.zip", "INE, reutilização com citação da fonte",
  "Censos 2021 por subsecção estatística",
  "INE", "Grelha 1 km Censos 2021, continente",
  "https://mapas.ine.pt/download/filesGPG/2021grid/GRID1K21_CONT.zip", "INE, reutilização com citação da fonte",
  "Censos 2021 por quadrícula de 1 km"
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
  descarregar(o$url, basename(o$url), o$fonte, o$conjunto, o$descricao, o$licenca)
}

message("Registo em ", ficheiro_registo)

################################################################################################
# Preparação e validação
################################################################################################

# Junta os dados por freguesia (CAOP 2025) e por concelho, valida os totais e
# grava as tabelas pequenas que alimentam os mapas (dados/tratados).

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(sf); library(terra); library(nanoparquet)
})
sf_use_s2(FALSE)

dir_brutos <- Sys.getenv("MAPAS_BRUTOS", "dados/brutos")
dir_tratados <- "dados/tratados"
dir.create(dir_tratados, recursive = TRUE, showWarnings = FALSE)
crs_pt <- 3763  # ETRS89 / Portugal TM06, em metros

validacao <- list()
conferir <- function(teste, obtido, esperado, tolerancia = 0) {
  ok <- abs(obtido - esperado) <= tolerancia
  validacao[[length(validacao) + 1]] <<- data.frame(
    teste = teste, obtido = obtido, esperado = esperado, tolerancia = tolerancia, ok = ok)
  message(if (ok) "  ok  " else "  FALHA ", teste, ": ", format(obtido, big.mark = " "),
          " (esperado ", format(esperado, big.mark = " "), ")")
  invisible(ok)
}

abrir_zip <- function(zip) {
  pasta <- file.path(tempdir(), tools::file_path_sans_ext(basename(zip)))
  if (!dir.exists(pasta)) unzip(file.path(dir_brutos, zip), exdir = pasta)
  list.files(pasta, pattern = "\\.gpkg$", recursive = TRUE, full.names = TRUE)[1]
}

ler_eredes <- function(id) as_tibble(read_parquet(file.path(dir_brutos, paste0("eredes_", id, ".parquet"))))

# Pontos em WKB (1 byte de ordem, 4 de tipo, 8 + 8 de coordenadas) para matriz lon/lat
pontos_wkb <- function(x) {
  bytes <- matrix(unlist(x, use.names = FALSE), nrow = 21)
  stopifnot(all(bytes[1, ] == as.raw(1)))
  xy <- readBin(as.vector(bytes[6:21, ]), "double", n = 2 * ncol(bytes), endian = "little")
  matrix(xy, ncol = 2, byrow = TRUE, dimnames = list(NULL, c("lon", "lat")))
}

# 1. Limites administrativos ------------------------------------------------------------
caop <- abrir_zip("CAOP_Continente_2025-gpkg.zip")
freguesias <- st_read(caop, "cont_freguesias", quiet = TRUE) |> st_transform(crs_pt) |>
  transmute(dtmnfr, freguesia = designacao_simplificada, concelho = municipio,
            distrito = distrito_ilha, nuts3, area_km2 = area_ha / 100)
concelhos <- st_read(caop, "cont_municipios", quiet = TRUE) |> st_transform(crs_pt) |>
  transmute(dtmn, concelho = municipio, distrito = distrito_ilha, nuts3, area_km2 = area_ha / 100)
message("CAOP 2025: ", nrow(freguesias), " freguesias, ", nrow(concelhos), " concelhos")

# 2. Censos 2021 nas freguesias de 2025 --------------------------------------------------
# A Lei 25-A/2025 repôs freguesias agregadas em 2013. O INE publica os Censos com os limites
# de 2021, por isso soma-se a população das subsecções estatísticas dentro dos limites novos.
# Há 310 subsecções desenhadas com arcos de curva: o GDAL converte-as em polígonos simples.
bgri_simples <- tempfile(fileext = ".gpkg")
gdal_utils("vectortranslate", abrir_zip("BGRI21_CONT.zip"), bgri_simples, options = c(
  "-nlt", "MULTIPOLYGON", "-nlt", "CONVERT_TO_LINEAR", "-sql", paste(
    "SELECT DTMN21, DTMNFR21, N_INDIVIDUOS, N_ALOJAMENTOS_FAMILIARES, N_EDIFICIOS_CLASSICOS,",
    "N_EDIFICIOS_1_OU_2_PISOS, N_AGREGADOS_DOMESTICOS_PRIVADOS, N_ALOJAMENTOS_FAM_CLASS_RHABITUAL,",
    "N_ALOJAMENTOS_FAM_CLASS_VAGOS_OU_RESID_SECUNDARIA, geom FROM BGRI21_CONT")))
bgri <- st_read(bgri_simples, quiet = TRUE) |> st_transform(crs_pt)
names(bgri)[1:9] <- c("dtmn21", "dtmnfr21", "pop", "aloj", "edif", "edif_baixos", "familias", "habituais", "vagos_ou_secundarios")
ponto <- suppressWarnings(st_point_on_surface(st_make_valid(bgri)))
dentro <- st_intersects(ponto, freguesias)
idx <- vapply(dentro, \(i) if (length(i)) i[1] else NA_integer_, integer(1))
fora <- which(is.na(idx))
if (length(fora)) idx[fora] <- st_nearest_feature(ponto[fora, ], freguesias)
censos <- bgri |> st_drop_geometry() |> mutate(dtmnfr = freguesias$dtmnfr[idx])

pop_continente <- 9855909  # INE, Censos 2021, resultados definitivos, Continente
conferir("Censos 2021: população do continente na BGRI", sum(censos$pop), pop_continente)
grelha <- st_read(abrir_zip("GRID1K21_CONT.zip"), quiet = TRUE,
                  query = "SELECT GRD_ID2021, N_INDIVIDUOS, geom FROM GRID1K21_CONT")
conferir("Censos 2021: população do continente na grelha de 1 km", sum(grelha$N_INDIVIDUOS, na.rm = TRUE), pop_continente)
dif <- censos |> filter(substr(dtmnfr, 1, 4) != dtmn21) |> summarise(trocada = sum(pop))
conferir("População que muda de concelho com a junção espacial", dif$trocada, 0, tolerancia = 500)
iguais <- intersect(censos$dtmnfr21, freguesias$dtmnfr)
trocada <- censos |> filter(dtmnfr21 %in% iguais, dtmnfr != dtmnfr21) |> summarise(p = sum(pop))
conferir("População trocada entre freguesias sem alteração de código", trocada$p, 0, tolerancia = 20000)

pop_freg <- censos |> summarise(across(c(pop, aloj, edif, edif_baixos, familias), sum), .by = dtmnfr)

# 3. Autoconsumo (UPAC) ------------------------------------------------------------------
upac <- ler_eredes("8-total-upac-mensal") |>
  transmute(data, dtmn = codconcelho, dtmnfr = codfreguesia, nivel = nivel_de_tensao,
            escalao = escalao_de_potencia_instalada, tecnologia = tipo_de_tecnologia,
            n = numero_de_instalacoes, kw = potencia_instalada_upac_kw)
ult_upac <- max(upac$data)
message("UPAC: ", format(min(upac$data)), " a ", format(ult_upac))
sem_par <- upac |> filter(data == ult_upac, !dtmnfr %in% freguesias$dtmnfr) |>
  summarise(n = sum(n), .by = dtmnfr)
conferir("UPAC no último mês em freguesias sem par na CAOP 2025", sum(sem_par$n), 0, tolerancia = 5)
upac_freg <- upac |> filter(data == ult_upac) |>
  summarise(upac_n = sum(n), upac_kw = sum(kw), upac_n_ate4 = sum(n[escalao == "]0, 4]"]), .by = dtmnfr)

# 4. Pontos de ligação para carregamento de veículos elétricos --------------------------
ve <- ler_eredes("postos_carregamento_ves") |>
  transmute(trimestre, dtmn = coddistritoconcelho, dtmnfr = coddistritoconcelhofreguesia,
            kw_por_ligacao = potencia_maxima_admissivel, n = num_instalacoes)
ult_ve <- max(ve$trimestre)
message("Carregamento de VE: ", min(ve$trimestre), " a ", ult_ve)
sem_par_ve <- ve |> filter(trimestre == ult_ve, !dtmnfr %in% freguesias$dtmnfr) |> summarise(n = sum(n))
conferir("Pontos de ligação de VE sem par na CAOP 2025", sem_par_ve$n, 0, tolerancia = 5)
ve_freg <- ve |> filter(trimestre == ult_ve) |> summarise(ve_n = sum(n), .by = dtmnfr)

# 5. Contratos ativos: servem para achar freguesias servidas por outros distribuidores ---
cpe <- ler_eredes("20-caracterizacao-pes-contrato-ativo") |>
  transmute(dtmnfr = coddistritoconcelhofreguesia, tipo = tipo_de_instalacao, nivel = nivel_de_tensao, n = cpes)
cpe_freg <- cpe |> summarise(cpe = sum(n), cpe_dom = sum(n[grepl("Dom", tipo)]), .by = dtmnfr)

# 6. Postes e postos de transformação -----------------------------------------------------
postes <- ler_eredes("apoios-baixa-tensao")
xy <- pontos_wkb(postes$geo_point_2d)
postes_xy <- terra::project(xy, from = "EPSG:4326", to = "EPSG:3763")
fv <- terra::vect(freguesias)
fv$i <- seq_len(nrow(fv))
raster_i <- terra::rasterize(fv, terra::rast(terra::ext(fv), resolution = 100, crs = "EPSG:3763"), "i", touches = TRUE)
i_poste <- terra::extract(raster_i, postes_xy)[, 1]
message("Postes: ", nrow(postes_xy), "; fora do continente: ", sum(is.na(i_poste)))
conferir("Postes fora dos limites do continente", sum(is.na(i_poste)), 0, tolerancia = 1000)
postes_freg <- tibble(dtmnfr = freguesias$dtmnfr[i_poste]) |> filter(!is.na(dtmnfr)) |> count(dtmnfr, name = "postes")

ptd <- ler_eredes("postos-transformacao-distribuicao")
xy_ptd <- terra::project(pontos_wkb(ptd$coordenadas_geo), from = "EPSG:4326", to = "EPSG:3763")
i_ptd <- terra::extract(raster_i, xy_ptd)[, 1]
conferir("Postos de transformação fora dos limites do continente", sum(is.na(i_ptd)), 0, tolerancia = 50)
ptd_tab <- tibble(x = xy_ptd[, 1], y = xy_ptd[, 2], dtmnfr = freguesias$dtmnfr[i_ptd],
                  kva = ptd$potencia_transformacao_kva, utilizacao = ptd$nivel_utilizacao)
ptd_freg <- ptd_tab |> filter(!is.na(dtmnfr)) |>
  summarise(ptd = n(), ptd_80 = sum(utilizacao %in% c("80%-99%", "+100%")), .by = dtmnfr)

# 7. Tabelas finais -----------------------------------------------------------------------
# Em algumas freguesias do Norte e Centro a baixa tensão é de outro distribuidor (cooperativas
# e outras entidades). Aí a E-REDES tem poucos contratos domésticos para as casas que existem,
# e as taxas por habitante não têm leitura. Regra: menos de 0,4 contratos por alojamento.
tab_freg <- freguesias |> st_drop_geometry() |>
  left_join(pop_freg, by = "dtmnfr") |> left_join(upac_freg, by = "dtmnfr") |>
  left_join(ve_freg, by = "dtmnfr") |> left_join(cpe_freg, by = "dtmnfr") |>
  left_join(postes_freg, by = "dtmnfr") |> left_join(ptd_freg, by = "dtmnfr") |>
  mutate(across(pop:ptd_80, \(x) coalesce(x, 0)),
         outro_distribuidor = cpe_dom / aloj < 0.4, area_km2 = round(area_km2, 4),
         upac_kw = round(upac_kw, 2)) |>
  select(-cpe) |> arrange(dtmnfr)
message("Freguesias servidas por outro distribuidor: ", sum(tab_freg$outro_distribuidor))

tab_conc <- concelhos |> st_drop_geometry() |> mutate(area_km2 = round(area_km2, 4)) |>
  left_join(tab_freg |>
              mutate(dtmn = substr(dtmnfr, 1, 4), pop_outro_distribuidor = if_else(outro_distribuidor, pop, 0)) |>
              summarise(across(c(pop, aloj, edif, edif_baixos, familias, ve_n, cpe_dom, postes, ptd, ptd_80,
                                 pop_outro_distribuidor), sum),
                        .by = dtmn), by = "dtmn") |> arrange(dtmn)

upac_conc_mes <- upac |> summarise(n = sum(n), kw = round(sum(kw), 2), .by = c(data, dtmn)) |> arrange(data, dtmn)
upac_cont_mes <- upac |> summarise(n = sum(n), kw = round(sum(kw), 2), .by = c(data, escalao)) |> arrange(data, escalao)
ve_conc_trim <- ve |> summarise(n = sum(n), .by = c(trimestre, dtmn)) |> arrange(trimestre, dtmn)
conferir("UPAC: soma dos concelhos igual ao total do último mês",
         sum(upac_conc_mes$n[upac_conc_mes$data == ult_upac]), sum(upac$n[upac$data == ult_upac]))
conferir("Concelhos com dados de UPAC em todos os meses",
         nrow(upac_conc_mes), 278 * n_distinct(upac$data))
conferir("Postes: soma das freguesias igual ao ficheiro", sum(tab_freg$postes), nrow(postes))

gravar <- function(x, nome) write.csv(x, file.path(dir_tratados, nome), row.names = FALSE, fileEncoding = "UTF-8")
gravar(tab_freg, "freguesias.csv"); gravar(tab_conc, "concelhos.csv")
gravar(upac_conc_mes, "upac_concelho_mes.csv"); gravar(upac_cont_mes, "upac_continente_mes.csv")
gravar(ve_conc_trim, "ve_concelho_trimestre.csv")

# 8. Limites simplificados, para os mapas ---------------------------------------------------
limites <- file.path(dir_tratados, "limites.gpkg")
if (file.exists(limites)) unlink(limites)
simples <- rmapshaper::ms_simplify(freguesias["dtmnfr"], keep = 0.03, keep_shapes = TRUE)
simples <- st_make_valid(simples) |> st_set_precision(1)
simples_conc <- simples |> mutate(dtmn = substr(dtmnfr, 1, 4)) |> group_by(dtmn) |> summarise(.groups = "drop")
st_write(simples, limites, "freguesias", quiet = TRUE)
st_write(simples_conc, limites, "concelhos", quiet = TRUE)
st_write(st_sf(nome = "Continente", geom = st_union(simples_conc)), limites, "continente", quiet = TRUE)

# 9. Matrizes para os relevos em 3D ----------------------------------------------------------
molde <- terra::rast(terra::ext(terra::vect(freguesias)) + 2000, resolution = 250, crs = "EPSG:3763")
postes_250 <- terra::rasterize(postes_xy, molde, fun = "length", background = 0)
terra::writeRaster(postes_250, file.path(dir_tratados, "postes_250m.tif"), overwrite = TRUE,
                   datatype = "INT2U", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2"))
conferir("Postes na matriz de 250 m", terra::global(postes_250, "sum")[1, 1], nrow(postes))

# A grelha do INE está em ETRS89-LAEA. Passa-se para o sistema dos mapas dividindo cada
# quadrícula em 100 partes iguais e somando-as em quadrículas de 1 km no sistema português.
g <- terra::vect(grelha[!is.na(grelha$N_INDIVIDUOS) & grelha$N_INDIVIDUOS > 0, ])
r <- terra::rasterize(g, terra::rast(terra::ext(g), resolution = 1000, crs = "EPSG:3035"), "N_INDIVIDUOS")
finos <- terra::as.data.frame(terra::disagg(r, 10) / 100, xy = TRUE, na.rm = TRUE)
finos_xy <- terra::project(as.matrix(finos[, 1:2]), from = "EPSG:3035", to = "EPSG:3763")
pop_1km <- terra::rasterize(finos_xy, terra::aggregate(molde, 4), values = finos[[3]], fun = "sum")
terra::writeRaster(pop_1km, file.path(dir_tratados, "populacao_1km.tif"), overwrite = TRUE,
                   datatype = "FLT4S", gdal = "COMPRESS=DEFLATE")
conferir("População na matriz de 1 km", terra::global(pop_1km, "sum", na.rm = TRUE)[1, 1], pop_continente, tolerancia = 500)

# 10. Quatro recortes de 12 x 12 km para ver os postes um a um -------------------------------
centros <- tibble(local = c("Lisboa", "Porto", "Covilhã", "Oleiros"),
                  lon = c(-9.1500, -8.6200, -7.5000, -7.9140), lat = c(38.7380, 41.1580, 40.2800, 39.9190))
cxy <- terra::project(as.matrix(centros[, c("lon", "lat")]), from = "EPSG:4326", to = "EPSG:3763")
recortes <- lapply(seq_len(nrow(centros)), \(i) {
  d <- sweep(postes_xy, 2, cxy[i, ])
  d <- d[abs(d[, 1]) <= 6000 & abs(d[, 2]) <= 6000, , drop = FALSE]
  data.frame(local = centros$local[i], x = round(d[, 1]), y = round(d[, 2]))
}) |> bind_rows()
gravar(recortes, "postes_recortes.csv")
print(count(recortes, local))

# 11. Luminárias de iluminação pública ------------------------------------------------------
# É uma fotografia do mês da recolha. Em parte do cadastro a tecnologia não está definida (em
# Lisboa, em quase todo), por isso o peso do LED é sempre sobre as luminárias com tecnologia.
lum <- ler_eredes("cadastro_iluminacao_publica") |>
  transmute(dtmn = coddistritoconcelho, dtmnfr = coddistritoconcelhofreguesia, lum = luminarias,
            kw = coalesce(potencia_instalada_total, 0) / 1000,
            tipo = case_when(tipo_de_lampada == "LED" ~ "led", tipo_de_lampada == "Sódio" ~ "sodio",
                             grepl("definido", tipo_de_lampada) ~ "nd", TRUE ~ "outras"))
alargar <- function(d, chave) d |> summarise(lum = sum(lum), kw = round(sum(kw), 2), .by = all_of(c(chave, "tipo"))) |>
  pivot_wider(names_from = tipo, values_from = c(lum, kw), values_fill = 0) |>
  mutate(lum = lum_led + lum_sodio + lum_outras + lum_nd, .after = 1) |> select(-kw_nd) |> arrange(.data[[chave]])
lum_freg <- lum |> filter(dtmnfr %in% freguesias$dtmnfr) |> alargar("dtmnfr")
lum_conc <- alargar(lum, "dtmn")
conferir("Luminárias em freguesias sem par na CAOP 2025", sum(lum$lum) - sum(lum_freg$lum), 0, tolerancia = 5000)
conferir("Luminárias: soma dos concelhos igual ao ficheiro", sum(lum_conc$lum), sum(lum$lum))
gravar(lum_freg, "luminarias_freguesia.csv"); gravar(lum_conc, "luminarias_concelho.csv")

# 12. Consumo nacional de 15 em 15 minutos ----------------------------------------------------
# A hora é a hora legal e marca o fim de cada quarto de hora. No dia em que a hora adianta, o
# ficheiro traz a zero a hora que não existe: sai daqui. No dia em que atrasa há 100 quartos.
nacional <- ler_eredes("consumo-total-nacional") |>
  transmute(data = as.Date(date), hora = time, across(c(bt, mt, at, mat, total), \(x) as.integer(round(x)))) |>
  filter(total > 0) |> distinct() |> arrange(data, hora)
por_dia <- count(nacional, data)
hora_muda <- as.Date(c("2023-03-26", "2024-03-31", "2025-03-30", "2026-03-29", "2023-10-29", "2024-10-27", "2025-10-26", "2026-10-25"))
conferir("Consumo nacional: dias incompletos", sum(por_dia$n != 96 & !por_dia$data %in% c(hora_muda, max(por_dia$data))), 0, tolerancia = 5)
conferir("Consumo nacional: dias em falta", as.integer(diff(range(nacional$data))) + 1 - nrow(por_dia), 0)
conferir("Consumo nacional, 1.º trimestre de 2025 (TWh; REN: 14,1)",
         round(sum(nacional$total[nacional$data >= "2025-01-01" & nacional$data <= "2025-03-31"]) / 1e9, 2), 14.1, tolerancia = 0.1)
nanoparquet::write_parquet(nacional, file.path(dir_tratados, "consumo_nacional_15min.parquet"), compression = "zstd")

# 13. Consumo mensal em baixa tensão -----------------------------------------------------------
mensal_bt <- ler_eredes("3-consumos-faturados-por-municipio-ultimos-10-anos") |>
  filter(nivel_de_tensao == "Baixa Tensão") |>
  transmute(ano = as.integer(ano), mes = as.integer(mes), dtmn = coddistritoconcelho,
            dtmnfr21 = coddistritoconcelhofreguesia, nome = freguesia, kwh = energia_ativa_kwh)
bt_conc_mes <- mensal_bt |> filter(dtmn %in% concelhos$dtmn) |>
  summarise(kwh = round(sum(kwh)), .by = c(ano, mes, dtmn)) |> arrange(ano, mes, dtmn)
conferir("Consumo mensal: concelhos com dados em todos os meses", nrow(bt_conc_mes), 278 * nrow(distinct(mensal_bt, ano, mes)))
conferir("Consumo mensal em BT fora dos concelhos (%, categoria OUTROS)",
         round(100 * (1 - sum(bt_conc_mes$kwh) / sum(mensal_bt$kwh)), 4), 0, tolerancia = 0.01)
gravar(bt_conc_mes, "consumo_bt_concelho_mes.csv")

# Agosto face à média de julho e setembro, por dia, em cinco verões (2021 a 2025). Usa-se a
# divisão de freguesias de 2021, a mesma dos Censos e a dos dados da E-REDES até abril de 2026. O
# índice é a mediana dos cinco anos, para que um mês fora do normal não mande no resultado.
dias_mes <- c("7" = 31, "8" = 31, "9" = 30)
freg21 <- censos |> mutate(outro = dtmnfr %in% tab_freg$dtmnfr[tab_freg$outro_distribuidor]) |>
  summarise(outro_distribuidor = sum(aloj[outro]) > 0.5 * sum(aloj), pop = sum(pop), aloj = sum(aloj),
            habituais = sum(habituais), vagos_ou_secundarios = sum(vagos_ou_secundarios), .by = dtmnfr21)
verao <- mensal_bt |> filter(ano %in% 2021:2025, mes %in% 7:9) |>
  summarise(dia = sum(kwh) / dias_mes[[as.character(mes[1])]], .by = c(dtmnfr21, ano, mes)) |>
  pivot_wider(names_from = mes, values_from = dia, names_prefix = "m") |> mutate(julset = (m7 + m9) / 2)
agosto <- verao |> summarise(kwh_dia_agosto = round(mean(m8), 1), kwh_dia_julset = round(mean(julset), 1),
                             indice = round(100 * median(m8 / julset), 4), .by = dtmnfr21) |>
  left_join(verao |> transmute(dtmnfr21, ano, i = round(100 * m8 / julset, 4)) |>
              pivot_wider(names_from = ano, values_from = i, names_prefix = "indice_"), by = "dtmnfr21")
nomes21 <- ler_eredes("3-consumos-faturados-por-municipio-ultimos-10-anos") |> filter(ano == "2025") |>
  distinct(dtmnfr21 = coddistritoconcelhofreguesia, nome = freguesia) |> distinct(dtmnfr21, .keep_all = TRUE) |>
  left_join(st_drop_geometry(freguesias) |> select(dtmnfr21 = dtmnfr, freguesia), by = "dtmnfr21") |>
  mutate(freguesia = coalesce(freguesia, nome)) |> select(-nome)
tab_agosto <- freg21 |> left_join(agosto, by = "dtmnfr21") |> left_join(nomes21, by = "dtmnfr21") |>
  mutate(dtmn = substr(dtmnfr21, 1, 4)) |> left_join(st_drop_geometry(concelhos) |> select(dtmn, concelho, distrito), by = "dtmn") |>
  relocate(freguesia, concelho, distrito, .after = dtmnfr21) |> relocate(outro_distribuidor, .after = last_col()) |> select(-dtmn) |> arrange(dtmnfr21)
sem_bt <- filter(tab_agosto, is.na(indice))
message("Freguesias de 2021 sem consumo em BT na E-REDES: ", nrow(sem_bt), " (", paste0(sem_bt$freguesia, ", ", sem_bt$concelho, collapse = "; "), ")")
conferir("Agosto: freguesias de 2021 na tabela", nrow(tab_agosto), 2882)
conferir("Agosto: freguesias sem consumo em BT que não são de outro distribuidor", sum(!sem_bt$outro_distribuidor), 0)
conferir("Agosto: população das freguesias de 2021", sum(tab_agosto$pop), pop_continente)
gravar(tab_agosto, "agosto_freguesia.csv")

# 14. Limites das freguesias de 2021, a partir das subsecções dos Censos -----------------------
f21 <- terra::aggregate(terra::vect(bgri["dtmnfr21"]), by = "dtmnfr21", count = FALSE)
f21 <- st_as_sf(f21)["dtmnfr21"] |> st_cast("MULTIPOLYGON", warn = FALSE)
f21 <- rmapshaper::ms_simplify(f21, keep = 0.02, keep_shapes = TRUE) |> st_make_valid() |> st_set_precision(1)
conferir("Limites: freguesias de 2021", nrow(f21), 2882)
st_write(f21, limites, "freguesias_2021", quiet = TRUE)

write.csv(bind_rows(validacao), "dados/validacao.csv", row.names = FALSE, fileEncoding = "UTF-8")
if (!all(bind_rows(validacao)$ok)) stop("Há validações falhadas: ver dados/validacao.csv")
message("Dados prontos em ", dir_tratados)

################################################################################################
# Post 1: população e autoconsumo
################################################################################################

# Post 1: onde vive a gente e onde está o autoconsumo.

# p1-dados
freg <- ler_tratado("freguesias.csv") |>
  mutate(densidade = pop / area_km2,
         taxa = if_else(outro_distribuidor, NA, 1000 * upac_n / pop))
mapa_freg <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")
contorno <- ler_limites("continente")
servidas <- filter(freg, !outro_distribuidor)

# p1-numeros
# Metade da população: freguesias por ordem de densidade, até somar metade dos habitantes
ordem <- freg |> arrange(desc(densidade)) |>
  mutate(ac_pop = cumsum(pop) / sum(pop), ac_area = cumsum(area_km2) / sum(area_km2),
         ac_upac = cumsum(upac_n) / sum(upac_n))
metade <- ordem |> filter(ac_pop >= 0.5) |> slice(1)
p1 <- list(
  taxa_media = 1000 * sum(servidas$upac_n) / sum(servidas$pop),
  n_metade = which(ordem$ac_pop >= 0.5)[1],
  area_metade = metade$ac_area, upac_metade = metade$ac_upac,
  alta = filter(freg, freguesia == "Benquerenças"),
  baixa = filter(freg, freguesia == "Encosta do Sol"))

# p1-relevo
# Esquerda: habitantes por km2 (Censos 2021, grelha de 1 km). Direita: instalações de
# autoconsumo por mil habitantes, por freguesia. Cada mapa tem a sua escala de alturas.
classes_taxa <- c(0, 10, 25, 40, 55, 75, Inf)
nomes_taxa <- c("menos de 10", "10 a 25", "25 a 40", "40 a 55", "55 a 75", "75 ou mais")
cores_taxa <- rampa$autoconsumo[c(1, 2, 3, 4, 5, 7)]

fazer_relevo_p1 <- function(ficheiro = "figuras/_relevo_post1.png", ...) {
  pop <- terra::rast("dados/tratados/populacao_1km.tif")
  molde <- terra::rast(terra::ext(pop), resolution = 500, crs = terra::crs(pop))
  v <- terra::vect(mapa_freg)
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  z_pop <- matriz_mapa(terra::disagg(pop, 2)); z_pop[is.na(z_pop)] <- 0
  z_taxa <- matriz_mapa(terra::rasterize(v, molde, "taxa"))
  c_pop <- cut(z_pop, c(-1, 25, 100, 500, 2000, 5000, 10000, Inf), labels = FALSE)
  c_pop <- matrix(rampa$pessoas[c_pop], nrow(z_pop))
  c_taxa <- matrix(cores_taxa[cut(z_taxa, classes_taxa, labels = FALSE, right = FALSE)], nrow(z_taxa))
  c_taxa[is.na(z_taxa)] <- cinza_mapa; z_taxa[is.na(z_taxa)] <- 0
  z_pop <- z_pop / max(z_pop[dentro]) + 0.02
  z_taxa <- 0.34 * z_taxa / max(z_taxa[dentro]) + 0.02
  z_pop[!dentro] <- NA; z_taxa[!dentro] <- NA
  meio <- matrix(NA, 36, sum(colSums(dentro) > 0))
  z <- rbind(aparar(z_pop, dentro), meio, aparar(z_taxa, dentro))
  k <- rbind(aparar(c_pop, dentro), meio, aparar(c_taxa, dentro)); k[is.na(z)] <- NA
  relevo_3d(z, k, ficheiro, exagero = 380, phi = 47, zoom = 0.74, ...)
}

# p1-relevo-figura
p1_relevo <- function(ficheiro = "figuras/_relevo_post1.png") {
  a <- p1$alta; b <- p1$baixa
  tela_3d(ficheiro, sobe = 0.075) +
    texto(0.035, 0.972, "Onde há picos de gente,\nfaltam picos de autoconsumo", 21, familia = letra_forte, entre = 1) +
    texto(0.035, 0.872, "Pessoas", 12.5, rampa$pessoas[6], letra_forte) +
    texto(0.035, 0.847, "habitantes por km²", 9.5, tinta_2) +
    texto(0.530, 0.872, "Autoconsumo", 12.5, rampa$autoconsumo[5], letra_forte) +
    texto(0.530, 0.847, "instalações por mil habitantes", 9.5, tinta_2) +
    texto(0.035, 0.196, paste0(b$freguesia, " (", b$concelho, ")"), 11, familia = letra_forte) +
    texto(0.035, 0.171, paste0(n_pt(b$pop), " habitantes\n", n_pt(b$upac_n), " instalações de autoconsumo"), 10, tinta_2, entre = 1.15) +
    texto(0.530, 0.196, paste0(a$freguesia, " (", a$concelho, ")"), 11, familia = letra_forte) +
    texto(0.530, 0.171, paste0(n_pt(a$pop), " habitantes\n", n_pt(a$upac_n), " instalações de autoconsumo"), 10, tinta_2, entre = 1.15) +
    texto(0.035, 0.098, rodape(paste(fonte_upac, fonte_ine, fonte_dgt, sep = ", "),
      "Cada mapa tem a sua escala de alturas. A cinzento, freguesias servidas por outro distribuidor."), 8, tinta_2, entre = 1.25)
}

# p1-mapa
p1_mapa <- function() {
  etiquetas <- tibble::tribble(
    ~freguesia,       ~lx,     ~ly,     ~fim_x,
    "Vau",            -268000,  -28000, -196000,
    "Encosta do Sol", -268000,  -92000, -157000,
    "Fernão Ferro",   -268000, -156000, -169000,
    "Benquerenças",    196000,  -40000,  192000)
  destaque <- inner_join(mapa_freg, etiquetas, by = "freguesia") |>
    mutate(rotulo = paste0(concelho, ": ", if_else(taxa < 10, n_pt(taxa, 1), n_pt(taxa))))
  destaque <- bind_cols(st_drop_geometry(destaque),
                        as_tibble(st_coordinates(suppressWarnings(st_point_on_surface(destaque)))))
  mapa_freg |>
    mutate(classe = cut(taxa, classes_taxa, nomes_taxa, right = FALSE)) |>
    ggplot() +
    geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = "white", linewidth = 0.12) +
    geom_sf(data = contorno, fill = NA, colour = "#a89a92", linewidth = 0.22) +
    geom_segment(data = destaque, aes(x = X, y = Y, xend = fim_x, yend = ly - 9000), colour = tinta, linewidth = 0.3) +
    geom_point(data = destaque, aes(X, Y), shape = 21, fill = "white", colour = tinta, size = 1.6, stroke = 0.5) +
    geom_text(data = destaque, aes(lx, ly, label = freguesia), family = letra_forte, size = 10 / .pt,
              hjust = 0, vjust = 1, colour = tinta) +
    geom_text(data = destaque, aes(lx, ly - 21000, label = rotulo), family = letra, size = 9.5 / .pt,
              hjust = 0, vjust = 1, colour = tinta_2) +
    scale_fill_manual(values = setNames(cores_taxa, nomes_taxa), na.value = cinza_mapa, drop = FALSE,
                      name = "Instalações por\nmil habitantes",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA, clip = "off") +
    labs(title = "Lisboa e Porto são os buracos\ndo mapa do autoconsumo",
         subtitle = paste0("Instalações por mil habitantes, por freguesia, em novembro de 2026.\nMédia do continente: ",
                           n_pt(p1$taxa_media, 1), "."),
         caption = rodape(paste(fonte_upac, fonte_ine, fonte_dgt, sep = ", "))) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02),
                        legend.justification = c(1, 0))
}

# p1-densidade
cortes <- c(0, 20, 50, 100, 250, 500, 1000, 2500, 5000, Inf)
nomes_dens <- c("menos de 20", "20 a 50", "50 a 100", "100 a 250", "250 a 500", "500 a 1000",
                "1000 a 2500", "2500 a 5000", "5000 ou mais")
por_densidade <- servidas |>
  mutate(classe = cut(densidade, cortes, nomes_dens, right = FALSE),
         `Por mil habitantes` = 1000 * upac_n / pop, `Por mil edifícios` = 1000 * upac_n / edif) |>
  pivot_longer(c(`Por mil habitantes`, `Por mil edifícios`), names_to = "medida", values_to = "valor") |>
  summarise(freguesias = n(), pop = sum(pop), upac = sum(upac_n), edif = sum(edif),
            q1 = quantile(valor, 0.25), q3 = quantile(valor, 0.75), .by = c(classe, medida)) |>
  mutate(taxa = if_else(medida == "Por mil habitantes", 1000 * upac / pop, 1000 * upac / edif),
         medida = factor(medida, c("Por mil habitantes", "Por mil edifícios"))) |>
  arrange(medida, classe)

p1_densidade <- function() {
  extremos <- por_densidade |> filter(taxa == max(taxa) | taxa == min(taxa) | classe == nomes_dens[9], .by = medida)
  ggplot(por_densidade, aes(taxa, forcats::fct_rev(classe))) +
    geom_segment(aes(x = q1, xend = q3, yend = forcats::fct_rev(classe)), colour = rampa$autoconsumo[2], linewidth = 3.2,
                 lineend = "round") +
    geom_point(size = 3.4, colour = cor[["autoconsumo"]]) +
    geom_text(data = extremos, aes(label = n_pt(taxa, 0)), family = letra_forte, size = 10 / .pt, vjust = -1.05, colour = tinta) +
    facet_wrap(~medida, nrow = 1, scales = "free_x") +
    scale_x_continuous(limits = c(0, NA), expand = expansion(c(0, 0.06)), labels = \(x) n_pt(x)) +
    scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
    labs(title = "Por habitante ganha o campo.\nPor edifício, ganham os arredores.",
         subtitle = "Instalações de autoconsumo, conforme a densidade da freguesia.\nPonto: taxa do grupo. Barra: metade central das freguesias.",
         x = NULL, y = "Habitantes por km² na freguesia",
         caption = rodape(paste(fonte_upac, fonte_ine, fonte_dgt, sep = ", "),
                          paste0(n_pt(nrow(servidas)), " freguesias do continente. Edifícios clássicos dos Censos 2021."))) +
    tema_grafico() + theme(panel.grid.major.y = element_blank(), panel.spacing.x = unit(22, "pt"),
                           axis.text.y = element_text(hjust = 1, margin = margin(r = 5)))
}

# p1-manchas
# Autocorrelação espacial. As taxas de freguesias pequenas variam mais por acaso, por isso
# padroniza-se cada taxa por Bayes empírico (como em spdep::EBImoran.mc) antes do I de Moran.
suppressPackageStartupMessages(library(spdep))
manchas <- mapa_freg |> filter(!outro_distribuidor)
viz <- poly2nb(manchas, queen = TRUE, snap = 50)
pesos <- nb2listw(viz, style = "W", zero.policy = TRUE)
b_eb <- sum(manchas$upac_n) / sum(manchas$pop)
p_eb <- manchas$upac_n / manchas$pop
s2_eb <- sum(manchas$pop * (p_eb - b_eb)^2) / sum(manchas$pop)
a_eb <- max(0, s2_eb - b_eb / mean(manchas$pop))
manchas$z <- (p_eb - b_eb) / sqrt(a_eb + b_eb / manchas$pop)
set.seed(2026)
moran_global <- moran.mc(manchas$z, pesos, nsim = 9999, zero.policy = TRUE)
set.seed(2026)
local <- localmoran_perm(manchas$z, pesos, nsim = 9999, zero.policy = TRUE, alternative = "two.sided")
manchas <- manchas |>
  mutate(p = p.adjust(local[, grep("Pr\\(z.*Sim", colnames(local))], "fdr"), viz_z = lag.listw(pesos, z, zero.policy = TRUE),
         tipo = case_when(p >= 0.05 | is.na(p) ~ "sem padrão claro",
                          z > mean(z) & viz_z > mean(z) ~ "alta, vizinhas altas",
                          z < mean(z) & viz_z < mean(z) ~ "baixa, vizinhas baixas",
                          z > mean(z) ~ "alta, vizinhas baixas", TRUE ~ "baixa, vizinhas altas"),
         tipo = factor(tipo, c("alta, vizinhas altas", "alta, vizinhas baixas", "sem padrão claro",
                               "baixa, vizinhas altas", "baixa, vizinhas baixas")))

p1_manchas <- function() {
  cores <- c("alta, vizinhas altas" = rampa$autoconsumo[6], "alta, vizinhas baixas" = rampa$autoconsumo[3],
             "sem padrão claro" = "#ececec", "baixa, vizinhas altas" = rampa$pessoas[3],
             "baixa, vizinhas baixas" = rampa$pessoas[6])
  ggplot(manchas) +
    geom_sf(data = contorno, fill = cinza_mapa, colour = NA) +
    geom_sf(aes(fill = tipo), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = "white", linewidth = 0.12) +
    geom_sf(data = contorno, fill = NA, colour = "#9a9a9a", linewidth = 0.22) +
    scale_fill_manual(values = cores, name = "Taxa da freguesia",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Duas grandes manchas baixas,\nà volta de Lisboa e do Porto",
         subtitle = paste0("I de Moran local da taxa de autoconsumo, freguesias contíguas.\nI global: ",
                           n_pt(moran_global$statistic, 2), " (p < 0,001). Significância a 5 %, com correção FDR."),
         caption = rodape(paste(fonte_upac, fonte_ine, fonte_dgt, sep = ", "))) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

# p1-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post1.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p1()
  guardar(p1_relevo(), "post1_1_relevo.jpg")
  guardar(p1_mapa(), "post1_2_mapa.png")
  guardar(p1_densidade(), "post1_3_densidade.png")
  guardar(p1_manchas(), "relatorio1_manchas.png")
}

################################################################################################
# Post 2: crescimento do autoconsumo
################################################################################################

# Post 2: onde o autoconsumo mais cresceu, de janeiro de 2023 a novembro de 2026.

# p2-dados
# Compara-se por concelho. Entre maio e setembro de 2026 a E-REDES passou as freguesias para a
# divisão de 2025, por isso os códigos de freguesia não são comparáveis ao longo da série.
conc <- ler_tratado("concelhos.csv")
upac_conc <- ler_tratado("upac_concelho_mes.csv")
upac_cont <- ler_tratado("upac_continente_mes.csv")
mes_ini <- min(upac_conc$data); mes_fim <- max(upac_conc$data)

cresc <- upac_conc |> filter(data %in% c(mes_ini, mes_fim)) |>
  mutate(t = if_else(data == mes_ini, "ini", "fim")) |> select(-data) |>
  pivot_wider(names_from = t, values_from = c(n, kw)) |>
  inner_join(conc, by = "dtmn") |>
  mutate(taxa_ini = 1000 * n_ini / pop, taxa_fim = 1000 * n_fim / pop,
         aumento = taxa_fim - taxa_ini, vezes = n_fim / n_ini)
mapa_cresc <- ler_limites("concelhos") |> left_join(cresc, by = "dtmn")
contorno <- ler_limites("continente")

# p2-numeros
dias <- as.numeric((seq(mes_fim, by = "month", length.out = 2)[2] - 1) - (seq(mes_ini, by = "month", length.out = 2)[2] - 1))
p2 <- list(n_ini = sum(cresc$n_ini), n_fim = sum(cresc$n_fim), mw_ini = sum(cresc$kw_ini) / 1000,
           mw_fim = sum(cresc$kw_fim) / 1000, dias = dias)
p2$por_dia <- (p2$n_fim - p2$n_ini) / dias
p2$minutos <- 24 * 60 / p2$por_dia
p2$max <- slice_max(cresc, aumento, n = 1); p2$min <- slice_min(cresc, aumento, n = 1)
modelo_conv <- lm(log(vezes) ~ log(taxa_ini), data = cresc)
p2$beta <- unname(coef(modelo_conv)[2])
p2$dp_ini <- sd(log(cresc$taxa_ini)); p2$dp_fim <- sd(log(cresc$taxa_fim))

# p2-relevo
cortes_c <- c(0, 5, 10, 20, 35, 50, Inf)
nomes_c <- c("menos de 5", "5 a 10", "10 a 20", "20 a 35", "35 a 50", "50 ou mais")
cores_c <- rampa$autoconsumo[c(1, 2, 3, 4, 5, 7)]
fazer_relevo_p2 <- function(ficheiro = "figuras/_relevo_post2.png", ...) {
  v <- terra::vect(mapa_cresc)
  molde <- terra::rast(terra::ext(v) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  a <- matriz_mapa(terra::rasterize(v, molde, "taxa_ini"))
  b <- matriz_mapa(terra::rasterize(v, molde, "taxa_fim"))
  pinta <- \(m) matrix(cores_c[cut(m, cortes_c, labels = FALSE, right = FALSE)], nrow(m))
  meio <- matrix(NA, 36, sum(colSums(dentro) > 0))
  z <- rbind(aparar(a, dentro), meio, aparar(b, dentro)) + 1.5
  k <- rbind(aparar(pinta(a), dentro), meio, aparar(pinta(b), dentro)); k[is.na(z)] <- NA
  relevo_3d(z, k, ficheiro, exagero = 210, phi = 47, zoom = 0.74, ...)
}
p2_relevo <- function(ficheiro = "figuras/_relevo_post2.png") {
  legenda <- tibble(nome = nomes_c, cor = cores_c, x = 0.035 + 0.158 * (0:5))
  tela_3d(ficheiro, sobe = 0.045) +
    texto(0.035, 0.972, "O autoconsumo mais do que\nduplicou em menos de quatro anos", 20, familia = letra_forte, entre = 1) +
    texto(0.035, 0.872, "Janeiro de 2023", 12.5, tinta, letra_forte) +
    texto(0.035, 0.847, paste0(n_pt(p2$n_ini), " instalações, ", n_pt(p2$mw_ini), " MW"), 9.5, tinta_2) +
    texto(0.530, 0.872, "Novembro de 2026", 12.5, tinta, letra_forte) +
    texto(0.530, 0.847, paste0(n_pt(p2$n_fim), " instalações, ", n_pt(p2$mw_fim), " MW"), 9.5, tinta_2) +
    texto(0.035, 0.196, "Instalações por mil habitantes, por concelho", 10, tinta, letra_forte) +
    annotate("rect", xmin = legenda$x, xmax = legenda$x + 0.150, ymin = 0.152, ymax = 0.168, fill = legenda$cor) +
    texto(legenda$x, 0.143, legenda$nome, 9, tinta_2) +
    texto(0.035, 0.098, rodape("E-REDES (autoconsumo), INE (Censos 2021), DGT (CAOP 2025)",
      "Os dois mapas têm a mesma escala de alturas e de cores."), 8, tinta_2, entre = 1.25)
}

# p2-mapa
p2_mapa <- function() {
  cortes_a <- c(0, 5, 10, 20, 25, 30, Inf)
  nomes_a <- c("menos de 5", "5 a 10", "10 a 20", "20 a 25", "25 a 30", "30 ou mais")
  etiquetas <- tibble::tribble(
    ~concelho,             ~lx,     ~ly,     ~fim_x,
    "Óbidos",              -268000,  -20000, -196000,
    "Amadora",             -268000,  -92000, -196000,
    "Ferreira do Zêzere",   196000,  -52000,  192000,
    "Santa Comba Dão",      196000,   40000,  192000)
  destaque <- inner_join(mapa_cresc, etiquetas, by = "concelho") |>
    mutate(rotulo = paste0("+", if_else(aumento < 10, n_pt(aumento, 1), n_pt(aumento)), " por mil"))
  destaque <- bind_cols(st_drop_geometry(destaque),
                        as_tibble(st_coordinates(suppressWarnings(st_point_on_surface(destaque)))))
  mapa_cresc |> mutate(classe = cut(aumento, cortes_a, nomes_a, right = FALSE)) |>
    ggplot() +
    geom_sf(aes(fill = classe), colour = "white", linewidth = 0.18) +
    geom_sf(data = contorno, fill = NA, colour = "#a89a92", linewidth = 0.22) +
    geom_segment(data = destaque, aes(X, Y, xend = fim_x, yend = ly - 9000), colour = tinta, linewidth = 0.3) +
    geom_point(data = destaque, aes(X, Y), shape = 21, fill = "white", colour = tinta, size = 1.6, stroke = 0.5) +
    geom_text(data = destaque, aes(lx, ly, label = concelho), family = letra_forte, size = 10 / .pt, hjust = 0, vjust = 1, colour = tinta) +
    geom_text(data = destaque, aes(lx, ly - 21000, label = rotulo), family = letra, size = 9.5 / .pt, hjust = 0, vjust = 1, colour = tinta_2) +
    scale_fill_manual(values = setNames(cores_c, nomes_a), drop = FALSE, name = "Aumento por\nmil habitantes",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA, clip = "off") +
    labs(title = "Por habitante, foi em Óbidos que\no autoconsumo mais cresceu",
         subtitle = paste0("Aumento das instalações por mil habitantes, de janeiro de 2023\na novembro de 2026. Em Óbidos passaram de ",
                           n_pt(p2$max$n_ini), " para ", n_pt(p2$max$n_fim), "."),
         caption = rodape("E-REDES (autoconsumo), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

# p2-escaloes
escaloes <- c("]0, 4]" = "até 4 kW", "]4, 20.7]" = "4 a 20,7 kW", "]20.7, 30]" = "20,7 a 30 kW",
              "]30, 1000]" = "30 a 1000 kW", ">1000" = "mais de 1000 kW")
contributo <- upac_cont |> filter(data %in% c(mes_ini, mes_fim)) |>
  mutate(t = if_else(data == mes_ini, "ini", "fim")) |> select(-data) |>
  pivot_wider(names_from = t, values_from = c(n, kw), values_fill = 0) |>
  transmute(escalao = factor(unname(escaloes[escalao]), escaloes), dn = n_fim - n_ini, dmw = (kw_fim - kw_ini) / 1000) |>
  arrange(escalao) |>
  mutate(grupo = factor(case_when(escalao == "até 4 kW" ~ "até 4 kW", escalao %in% c("4 a 20,7 kW", "20,7 a 30 kW") ~ "4 a 30 kW",
                                  TRUE ~ "mais de 30 kW"), c("até 4 kW", "4 a 30 kW", "mais de 30 kW")))
partes <- contributo |> summarise(dn = sum(dn), dmw = sum(dmw), .by = grupo) |>
  pivot_longer(c(dn, dmw), names_to = "medida", values_to = "v") |>
  mutate(parte = v / sum(v), .by = medida)

p2_escaloes <- function() {
  tot <- summarise(partes, v = sum(v), .by = medida)
  titulo <- c(dn = paste0("+", n_pt(tot$v[tot$medida == "dn"]), " instalações"),
              dmw = paste0("+", n_pt(tot$v[tot$medida == "dmw"]), " MW de potência"))
  d <- partes |> mutate(medida = factor(titulo[medida], titulo), grupo = forcats::fct_rev(grupo))
  ggplot(d, aes(parte, grupo)) +
    geom_col(aes(fill = grupo), width = 0.62) +
    geom_text(aes(label = pct(parte), x = parte), family = letra_forte, size = 12 / .pt, hjust = -0.18, colour = tinta) +
    facet_wrap(~medida, ncol = 1) +
    scale_fill_manual(values = c("até 4 kW" = rampa$autoconsumo[3], "4 a 30 kW" = rampa$autoconsumo[4], "mais de 30 kW" = rampa$autoconsumo[6]), guide = "none") +
    scale_x_continuous(limits = c(0, 1), expand = expansion(c(0, 0.04)), labels = NULL) +
    labs(title = "As pequenas fazem o número.\nAs grandes fazem a potência.",
         subtitle = "Peso de cada escalão de potência no crescimento do autoconsumo\nentre janeiro de 2023 e novembro de 2026.",
         x = NULL, y = NULL, caption = rodape("E-REDES (autoconsumo)", "Escalões pela potência instalada de cada unidade.")) +
    tema_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(hjust = 1, size = 10.5, colour = tinta, margin = margin(r = 6)),
                           strip.text = element_text(size = 13), panel.spacing.y = unit(26, "pt"))
}

# p2-convergencia
p2_convergencia <- function() {
  nomes <- c("Óbidos", "Amadora", "Lisboa", "Porto", "Alcoutim", "Covilhã", "Vila Velha de Ródão", "Alfândega da Fé", "Odivelas", "Sousel", "Montijo")
  grelha_x <- tibble(taxa_ini = exp(seq(log(min(cresc$taxa_ini)), log(max(cresc$taxa_ini)), length.out = 100)))
  prev <- predict(modelo_conv, grelha_x, interval = "confidence") |> exp() |> as_tibble() |> bind_cols(grelha_x)
  ggplot(cresc, aes(taxa_ini, vezes)) +
    geom_ribbon(data = prev, aes(y = fit, ymin = lwr, ymax = upr), fill = "#d5d5d5", alpha = 0.7) +
    geom_line(data = prev, aes(y = fit), colour = tinta_2, linewidth = 0.6) +
    geom_point(aes(size = pop), shape = 21, fill = cor[["autoconsumo"]], colour = "white", stroke = 0.35, alpha = 0.85) +
    ggrepel::geom_text_repel(data = filter(cresc, concelho %in% nomes), aes(label = concelho), family = letra, size = 9.5 / .pt,
                             colour = tinta, bg.color = "white", bg.r = 0.18, min.segment.length = 0.1, segment.size = 0.25,
                             box.padding = 0.45, seed = 7, max.overlaps = Inf) +
    scale_x_log10(breaks = c(1.5, 3, 5, 10, 20, 35), labels = \(x) n_pt(x, ifelse(x == 1.5, 1, 0))) +
    scale_y_continuous(breaks = 2:5, labels = \(x) paste0("× ", x), limits = c(1.6, 4.85)) +
    scale_size_area(max_size = 9, guide = "none") +
    labs(title = "Quem partiu atrás cresceu mais\ndepressa, mas a distância mantém-se",
         subtitle = "Cada ponto é um concelho; o tamanho é a população. A linha é a\nregressão entre concelhos, com intervalo de confiança a 95 %.",
         x = "Instalações por mil habitantes em janeiro de 2023 (escala logarítmica)",
         y = "Multiplicação até novembro de 2026",
         caption = rodape("E-REDES (autoconsumo), INE (Censos 2021)")) +
    tema_grafico()
}

# p2-mensal
mensal <- upac_cont |> summarise(n = sum(n), .by = data) |> arrange(data) |> mutate(novas = n - lag(n)) |> filter(!is.na(novas))
p2_mensal <- function() {
  media <- mean(mensal$novas)
  ggplot(mensal, aes(data, novas)) +
    geom_col(fill = cor[["autoconsumo"]], width = 22) +
    geom_hline(yintercept = media, colour = tinta_2, linewidth = 0.5, linetype = "42") +
    annotate("text", x = max(mensal$data) + 15, y = media, label = paste0("média ", n_pt(media)), family = letra_forte,
             size = 10 / .pt, hjust = 1, vjust = -0.7, colour = tinta) +
    scale_x_date(breaks = as.Date(paste0(2024:2026, "-01-01")), labels = \(x) format(x, "%Y"), expand = expansion(add = 20)) +
    scale_y_continuous(labels = \(x) n_pt(x), expand = expansion(c(0, 0.05))) +
    labs(title = paste0("Em média, mais uma instalação\na cada ", n_pt(p2$minutos), " minutos"),
         subtitle = "Aumento líquido mensal do número de unidades de autoconsumo.",
         x = NULL, y = NULL, caption = rodape("E-REDES (autoconsumo)", "Diferença entre o total de cada mês e o do mês anterior.")) +
    tema_grafico() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(margin = margin(t = 5)))
}

# p2-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post2.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p2()
  guardar(p2_relevo(), "post2_1_relevo.jpg")
  guardar(p2_mapa(), "post2_2_mapa.png")
  guardar(p2_escaloes(), "post2_3_escaloes.png")
  guardar(p2_convergencia(), "post2_4_convergencia.png")
  guardar(p2_mensal(), "relatorio2_mensal.png")
}

################################################################################################
# Post 3: carros elétricos e autoconsumo
################################################################################################

# Post 3: pontos de ligação para carregar carros elétricos, comparados com o autoconsumo.

# p3-dados
# Um ponto de ligação é uma ligação à rede para um posto de carregamento, público ou privado.
# Pode servir mais do que um carregador, por isso não é uma contagem de carregadores.
conc <- ler_tratado("concelhos.csv")
freg <- ler_tratado("freguesias.csv")
ve_conc <- ler_tratado("ve_concelho_trimestre.csv")
upac_conc <- ler_tratado("upac_concelho_mes.csv")
tri_ini <- min(ve_conc$trimestre); tri_fim <- max(ve_conc$trimestre)
fim_do_trimestre <- function(tri) as.Date(sprintf("%s-%02d-01", substr(tri, 1, 4), 3 * as.integer(substr(tri, 6, 6))))

carros <- conc |>
  inner_join(upac_conc |> filter(data == fim_do_trimestre(tri_fim)) |> select(dtmn, upac_n = n), by = "dtmn") |>
  mutate(taxa_ve = 1e4 * ve_n / pop, taxa_upac = 1000 * upac_n / pop)
mapa_carros <- ler_limites("concelhos") |> left_join(carros, by = "dtmn")
contorno <- ler_limites("continente")

# p3-numeros
# Só contam as freguesias servidas pela E-REDES: nas outras, os postos ligam-se a outra rede
servidas <- filter(freg, !outro_distribuidor)
sem_ponto <- filter(servidas, ve_n == 0)
p3 <- list(n_ini = sum(ve_conc$n[ve_conc$trimestre == tri_ini]), n_fim = sum(ve_conc$n[ve_conc$trimestre == tri_fim]),
           freg_sem = nrow(sem_ponto), area_sem = sum(sem_ponto$area_km2) / sum(servidas$area_km2),
           pop_sem = sum(sem_ponto$pop) / sum(servidas$pop), max = slice_max(carros, taxa_ve, n = 1),
           rho = cor.test(carros$taxa_ve, carros$taxa_upac, method = "spearman", exact = FALSE))
indice <- bind_rows(
  ve_conc |> summarise(n = sum(n), .by = trimestre) |> transmute(data = fim_do_trimestre(trimestre), n, serie = "Pontos de ligação para carros"),
  upac_conc |> summarise(n = sum(n), .by = data) |> mutate(serie = "Autoconsumo")) |>
  filter(data >= fim_do_trimestre(tri_ini), data <= fim_do_trimestre(tri_fim)) |>
  arrange(serie, data) |> mutate(indice = 100 * n / first(n), .by = serie)
p3$vezes_ve <- p3$n_fim / p3$n_ini
p3$vezes_upac <- with(filter(indice, serie == "Autoconsumo"), last(n) / first(n))

# p3-relevo
cortes_ve <- c(0, 5, 7.5, 10, 15, 20, Inf)
nomes_ve <- c("menos de 5", "5 a 7,5", "7,5 a 10", "10 a 15", "15 a 20", "20 ou mais")
cores_ve <- rampa$carros[c(1, 2, 3, 4, 5, 7)]
cortes_up <- c(0, 10, 20, 35, 45, 55, Inf)
cores_up <- rampa$autoconsumo[c(1, 2, 3, 4, 5, 7)]
fazer_relevo_p3 <- function(ficheiro = "figuras/_relevo_post3.png", ...) {
  v <- terra::vect(mapa_carros)
  molde <- terra::rast(terra::ext(v) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  a <- matriz_mapa(terra::rasterize(v, molde, "taxa_ve"))
  b <- matriz_mapa(terra::rasterize(v, molde, "taxa_upac"))
  pinta <- \(m, cortes, cores) matrix(cores[cut(m, cortes, labels = FALSE, right = FALSE)], nrow(m))
  meio <- matrix(NA, 36, sum(colSums(dentro) > 0))
  z <- rbind(aparar(a / max(a, na.rm = TRUE), dentro), meio, aparar(b / max(b, na.rm = TRUE), dentro)) + 0.02
  k <- rbind(aparar(pinta(a, cortes_ve, cores_ve), dentro), meio, aparar(pinta(b, cortes_up, cores_up), dentro)); k[is.na(z)] <- NA
  relevo_3d(z, k, ficheiro, exagero = 210, phi = 47, zoom = 0.74, ...)
}
p3_relevo <- function(ficheiro = "figuras/_relevo_post3.png") {
  tela_3d(ficheiro, sobe = 0.045) +
    texto(0.035, 0.972, "Carros elétricos e painéis:\ndois mapas diferentes", 21, familia = letra_forte, entre = 1) +
    texto(0.035, 0.872, "Carros elétricos", 12.5, rampa$carros[6], letra_forte) +
    texto(0.035, 0.847, "pontos de ligação por 10 mil hab.", 9.5, tinta_2) +
    texto(0.530, 0.872, "Autoconsumo", 12.5, rampa$autoconsumo[5], letra_forte) +
    texto(0.530, 0.847, "instalações por mil habitantes", 9.5, tinta_2) +
    texto(0.035, 0.196, paste0("Máximo: ", p3$max$concelho), 11, familia = letra_forte) +
    texto(0.035, 0.171, paste0(n_pt(p3$max$taxa_ve, 1), " pontos por 10 mil habitantes\n", n_pt(p3$max$taxa_upac), " instalações por mil"), 10, tinta_2, entre = 1.15) +
    texto(0.530, 0.196, paste0("Máximo: ", slice_max(carros, taxa_upac, n = 1)$concelho), 11, familia = letra_forte) +
    texto(0.530, 0.171, paste0(n_pt(max(carros$taxa_upac)), " instalações por mil habitantes\n", n_pt(slice_max(carros, taxa_upac, n = 1)$taxa_ve, 1), " pontos por 10 mil"), 10, tinta_2, entre = 1.15) +
    texto(0.035, 0.098, rodape("E-REDES (set. 2026), INE (Censos 2021), DGT (CAOP 2025)",
      "Por concelho. Cada mapa tem a sua escala de alturas."), 8, tinta_2, entre = 1.25)
}

# p3-densidade
cortes_d <- c(0, 20, 50, 100, 250, 500, 1000, 2500, 5000, Inf)
nomes_d <- c("menos\nde 20", "20 a\n50", "50 a\n100", "100 a\n250", "250 a\n500", "500 a\n1000", "1000 a\n2500", "2500 a\n5000", "5000\nou mais")
cruz <- servidas |> mutate(classe = cut(pop / area_km2, cortes_d, nomes_d, right = FALSE)) |>
  summarise(`Pontos de ligação para carros` = sum(ve_n) / sum(pop), Autoconsumo = sum(upac_n) / sum(pop), .by = classe) |>
  mutate(`Pontos de ligação para carros` = `Pontos de ligação para carros` / (sum(servidas$ve_n) / sum(servidas$pop)),
         Autoconsumo = Autoconsumo / (sum(servidas$upac_n) / sum(servidas$pop))) |>
  pivot_longer(-classe, names_to = "serie", values_to = "razao") |> arrange(serie, classe)
p3_densidade <- function() {
  cores <- c("Pontos de ligação para carros" = cor[["carros"]], "Autoconsumo" = cor[["autoconsumo"]])
  pontas <- filter(cruz, classe %in% nomes_d[c(1, 9)])
  ggplot(cruz, aes(classe, razao, colour = serie, group = serie)) +
    geom_hline(yintercept = 1, colour = tinta_2, linewidth = 0.35, linetype = "42") +
    annotate("text", x = 0.6, y = 1.035, label = "média do continente", family = letra, size = 9 / .pt, hjust = 0, colour = tinta_2) +
    geom_line(linewidth = 1.1) + geom_point(size = 3) +
    geom_text(data = pontas, aes(label = paste0("× ", n_pt(razao, 1)), vjust = if_else(razao > 0.9, -1.1, 2)),
              family = letra_forte, size = 11 / .pt, colour = tinta, show.legend = FALSE) +
    annotate("text", x = 2.1, y = 1.70, label = "Autoconsumo", family = letra_forte, size = 11 / .pt, hjust = 0, colour = tinta) +
    annotate("text", x = 1.75, y = 0.42, label = "Pontos de ligação\npara carros elétricos", family = letra_forte, size = 11 / .pt, hjust = 0, lineheight = 1, colour = tinta) +
    scale_colour_manual(values = cores, guide = "none") +
    scale_y_continuous(limits = c(0, 1.8), breaks = seq(0, 1.5, 0.5), labels = \(x) n_pt(x, 1), expand = expansion(c(0, 0.02))) +
    scale_x_discrete(expand = expansion(add = 0.5)) +
    labs(title = "Nas cidades há mais ligações para\ncarros e menos autoconsumo",
         subtitle = "Taxa por habitante em cada grupo de freguesias,\ncomparada com a média do continente.",
         x = "Habitantes por km² na freguesia", y = NULL,
         caption = rodape("E-REDES (carros, set. 2026; autoconsumo, nov. 2026), INE (Censos 2021)")) +
    tema_grafico() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 8.5, lineheight = 0.95, margin = margin(t = 4)))
}

# p3-dispersao
p3_dispersao <- function() {
  nomes <- c("Cascais", "Óbidos", "Lisboa", "Porto", "Amadora", "Albufeira", "Arruda dos Vinhos", "Paredes de Coura", "Vila Nova de Poiares",
             "Covilhã", "Nazaré", "Vila Velha de Ródão", "Oeiras", "Braga", "Mação")
  mx <- sum(carros$upac_n) / sum(carros$pop) * 1000; my <- sum(carros$ve_n) / sum(carros$pop) * 1e4
  ggplot(carros, aes(taxa_upac, taxa_ve)) +
    geom_vline(xintercept = mx, colour = tinta_2, linewidth = 0.35, linetype = "42") +
    geom_hline(yintercept = my, colour = tinta_2, linewidth = 0.35, linetype = "42") +
    geom_point(aes(size = pop), shape = 21, fill = cor[["carros"]], colour = "white", stroke = 0.35, alpha = 0.85) +
    ggrepel::geom_text_repel(data = filter(carros, concelho %in% nomes), aes(label = concelho), family = letra, size = 9.5 / .pt,
                             colour = tinta, bg.color = "white", bg.r = 0.18, min.segment.length = 0.1, segment.size = 0.25,
                             box.padding = 0.4, seed = 3, max.overlaps = Inf) +
    annotate("text", x = mx + 1, y = 34.2, label = paste0("média ", n_pt(mx, 1)), family = letra, size = 9 / .pt, hjust = 0, colour = tinta_2) +
    annotate("text", x = 82, y = my + 0.9, label = paste0("média ", n_pt(my, 1)), family = letra, size = 9 / .pt, hjust = 1, colour = tinta_2) +
    scale_size_area(max_size = 10, guide = "none") +
    scale_x_continuous(limits = c(0, 82), expand = expansion(c(0, 0.02)), labels = \(x) n_pt(x)) +
    scale_y_continuous(limits = c(0, 35), expand = expansion(c(0, 0.02)), labels = \(x) n_pt(x)) +
    labs(title = "Mais autoconsumo não quer dizer\nmais ligações para carros",
         subtitle = paste0("Cada ponto é um concelho; o tamanho é a população.\nCorrelação de Spearman entre as duas taxas: ",
                           n_pt(p3$rho$estimate, 2), " (p = ", n_pt(p3$rho$p.value, 2), ")."),
         x = "Instalações de autoconsumo por mil habitantes",
         y = "Pontos de ligação para carros por 10 mil habitantes",
         caption = rodape("E-REDES (set. 2026), INE (Censos 2021)")) +
    tema_grafico()
}

# p3-indice
p3_indice <- function() {
  cores <- c("Pontos de ligação para carros" = cor[["carros"]], "Autoconsumo" = cor[["autoconsumo"]])
  fim <- indice |> slice_max(data, n = 1, by = serie)
  ggplot(indice, aes(data, indice, colour = serie)) +
    geom_hline(yintercept = 100, colour = tinta_2, linewidth = 0.35) +
    geom_line(linewidth = 1.1, lineend = "round") +
    geom_point(data = fim, size = 3.2) +
    geom_text(data = fim, aes(label = paste0("× ", n_pt(indice / 100, 1))), family = letra_forte, size = 13 / .pt, hjust = -0.25, colour = tinta) +
    annotate("text", x = as.Date("2025-01-20"), y = 262, label = "Pontos de ligação\npara carros elétricos", family = letra_forte, size = 11 / .pt, hjust = 1, lineheight = 1, colour = tinta) +
    annotate("text", x = as.Date("2025-06-01"), y = 158, label = "Autoconsumo", family = letra_forte, size = 11 / .pt, hjust = 0, colour = tinta) +
    scale_colour_manual(values = cores, guide = "none") +
    scale_x_date(breaks = as.Date(paste0(2024:2026, "-01-01")), labels = \(x) format(x, "%Y"), expand = expansion(c(0.01, 0.17))) +
    scale_y_continuous(limits = c(90, 350), breaks = seq(100, 350, 50), labels = \(x) n_pt(x)) +
    labs(title = "As ligações para carros elétricos\ncrescem mais depressa",
         subtitle = "Pontos de ligação e unidades de autoconsumo no continente.\nÍndice, março de 2023 = 100.",
         x = NULL, y = NULL, caption = rodape("E-REDES", "Pontos de ligação: dados trimestrais. Autoconsumo: dados mensais.")) +
    tema_grafico() + theme(panel.grid.major.x = element_blank())
}

# p3-vazios
mapa_vazios <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr") |>
  mutate(caso = case_when(outro_distribuidor ~ "outro", ve_n > 0 ~ "com", TRUE ~ "sem"),
         caso = factor(caso, c("com", "sem", "outro")))
p3_vazios <- function() {
  ggplot(mapa_vazios) +
    geom_sf(aes(fill = caso), colour = NA) +
    geom_sf(data = mapa_carros, fill = NA, colour = "white", linewidth = 0.12) +
    geom_sf(data = contorno, fill = NA, colour = "#9a9a9a", linewidth = 0.22) +
    scale_fill_manual(values = c(com = cor[["carros"]], sem = "#e3e3e3", outro = "#a9a9a9"), name = NULL,
                      labels = c(com = "com pelo menos um\nponto de ligação", sem = "sem nenhum", outro = "outro distribuidor"),
                      guide = guide_legend(keyheight = unit(16, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Metade do território ainda não tem\nligação para postos de carregamento",
         subtitle = paste0(n_pt(p3$freg_sem), " freguesias não têm ponto de ligação à rede para postos\nde carregamento. São ",
                           pct(p3$area_sem), " da área, mas só ", pct(p3$pop_sem), " da população."),
         caption = rodape(paste(fonte_ve, fonte_ine, fonte_dgt, sep = ", "),
                          paste0("Contas feitas nas ", n_pt(nrow(servidas)), " freguesias servidas pela E-REDES."))) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1, 0.06), legend.justification = c(1, 0),
                        legend.text = element_text(size = 10, lineheight = 1))
}

# p3-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post3.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p3()
  guardar(p3_relevo(), "post3_1_relevo.jpg")
  guardar(p3_densidade(), "post3_2_densidade.png")
  guardar(p3_indice(), "post3_3_indice.png")
  guardar(p3_vazios(), "post3_4_vazios.png")
  guardar(p3_dispersao(), "relatorio3_dispersao.png")
}

################################################################################################
# Post 4: postes de baixa tensão
################################################################################################

# Post 4: Portugal continental desenhado pelos postes (apoios) da rede de baixa tensão.

# p4-dados
freg <- ler_tratado("freguesias.csv") |>
  mutate(razao = if_else(outro_distribuidor, NA, postes / pop))
conc <- ler_tratado("concelhos.csv") |> mutate(razao = postes / pop, por_km2 = postes / area_km2)
mapa_postes <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")
postes_250 <- terra::rast("dados/tratados/postes_250m.tif")
recortes <- ler_tratado("postes_recortes.csv")

# p4-numeros
mais <- filter(freg, postes > pop)
p4 <- list(total = sum(freg$postes), pop = sum(freg$pop), por_poste = sum(freg$pop) / sum(freg$postes),
           freg_mais = nrow(mais), pop_mais = sum(mais$pop) / sum(freg$pop),
           area_mais = sum(mais$area_km2) / sum(freg$area_km2),
           max = slice_max(conc, razao, n = 1), min = slice_min(conc, razao, n = 1),
           max_freg = slice_max(freg, razao, n = 1),
           denso = slice_max(conc, por_km2, n = 1))

# p4-estilo
rampa_postes <- c("#33270b", "#6b4d0b", "#a87608", "#f2a600", "#ffcf5c", "#fff4d6")

# p4-pontos
p4_pontos <- function() {
  d <- terra::as.data.frame(postes_250, xy = TRUE) |> setNames(c("x", "y", "n")) |>
    mutate(n = if_else(n > 0, pmin(n, 40), NA))
  ggplot(d, aes(x, y, fill = n)) +
    geom_raster() +
    scale_fill_gradientn(colours = rampa_postes[2:6], trans = "log10", na.value = "transparent", guide = "none") +
    coord_sf(crs = 3763, xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Este mapa só tem postes",
         subtitle = paste0(n_pt(p4$total), " apoios da rede de baixa tensão.\nNem fronteiras, nem estradas, nem rios: ",
                           "o país aparece sozinho."),
         caption = rodape("E-REDES (apoios de baixa tensão, nov. 2026)",
                          "Cada ponto é um quadrado de 250 m com pelo menos um poste; mais claro, mais postes.")) +
    tema_noite()
}

# p4-relevo
fazer_relevo_p4 <- function(ficheiro = "figuras/_relevo_post4.png", ...) {
  km <- terra::aggregate(postes_250, 4, "sum")
  molde <- terra::rast(terra::ext(km), resolution = 500, crs = terra::crs(km))
  dentro <- !is.na(matriz_mapa(terra::rasterize(terra::vect(mapa_conc), molde)))
  z <- matriz_mapa(terra::disagg(km, 2))
  z[is.na(z)] <- 0
  k <- matrix(rampa_postes[cut(z, c(-1, 0, 10, 40, 100, 200, Inf), labels = FALSE)], nrow(z))
  k[z == 0] <- "#1c232b"
  z <- z + 0.02 * max(z); z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 130, theta = -12, phi = 42, zoom = 0.70,
            luz_int = 330, ambiente = "#5f5f5f", ...)
}
p4_relevo <- function(ficheiro = "figuras/_relevo_post4.png") {
  tela_3d(ficheiro, noite, sobe = 0.012) +
    texto(0.035, 0.972, "Uma floresta de postes no Noroeste,\nquase um deserto no Alentejo", 19, claro, letra_forte, entre = 1) +
    texto(0.035, 0.868, "Postes de baixa tensão por km²", 11, claro_2) +
    texto(0.035, 0.098, rodape("E-REDES (apoios de baixa tensão, nov. 2026), DGT (CAOP 2025)",
      "A altura é o número de postes em cada quadrado de 1 km."), 8, claro_2, entre = 1.25)
}

# p4-razao
p4_razao <- function() {
  cortes <- c(0, 0.1, 0.25, 0.5, 1, 2, Inf)
  nomes <- c("menos de 10", "10 a 25", "25 a 50", "50 a 100", "100 a 200", "200 ou mais")
  cores <- c("#1d2a38", "#2c4258", "#45647f", "#6f92ac", "#f2a600", "#ffe08a")
  mapa_postes |> mutate(classe = cut(razao, cortes, nomes, include.lowest = TRUE)) |>
    ggplot() +
    geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), na.value = "#4a4a4a", drop = FALSE, name = "Postes por\n100 habitantes",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = paste0("Em ", n_pt(p4$freg_mais), " freguesias há mais\npostes do que pessoas"),
         subtitle = paste0("A amarelo, as freguesias com mais de um poste por habitante.\nSão ", pct(p4$area_mais),
                           " do território e ", pct(p4$pop_mais, 1), " da população."),
         caption = rodape("E-REDES (apoios de baixa tensão, nov. 2026), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

# p4-recortes
p4_recortes <- function() {
  ordem <- c("Lisboa", "Porto", "Covilhã", "Oleiros")
  contas <- count(recortes, local) |> mutate(rotulo = paste0(local, ": ", n_pt(n), " postes"))
  rot <- setNames(contas$rotulo, contas$local)
  recortes |> mutate(local = factor(rot[local], rot[ordem])) |>
    ggplot(aes(x, y)) +
    geom_point(colour = "#ffd980", size = 0.3, stroke = 0) +
    facet_wrap(~local, nrow = 2) +
    coord_equal(xlim = c(-6000, 6000), ylim = c(-6000, 6000), expand = FALSE) +
    labs(title = "A mesma área, quatro redes",
         subtitle = "Cada ponto é um poste, em quadrados de 12 por 12 km.\nNo centro de Lisboa e do Porto quase não há postes de baixa tensão.",
         caption = rodape("E-REDES (apoios de baixa tensão, nov. 2026)")) +
    tema_noite() + theme(strip.text = element_text(family = letra_forte, size = 11.5, colour = claro, hjust = 0, margin = margin(b = 4)),
                         panel.background = element_rect(fill = "#131a22", colour = NA), panel.spacing = unit(12, "pt"))
}

# p4-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post4.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p4()
  guardar(p4_pontos(), "post4_1_postes.png")
  guardar(p4_relevo(), "post4_2_relevo.jpg")
  guardar(p4_razao(), "post4_3_mais_postes_do_que_pessoas.png")
  guardar(p4_recortes(), "post4_4_recortes.png")
}

################################################################################################
# Post 5: a noite de Natal
################################################################################################


# p5-dados
# Consumo em baixa tensão (casas e pequenos negócios), em MW. A hora marca o fim de cada
# quarto de hora. A noite de Natal vai das 0h de 24 às 24h de 25 de dezembro (q de 0 a 191).
# Dia normal: dias úteis de 9 a 21 de dezembro do mesmo ano.
carga <- ler_carga()
anos_natal <- carga |> filter(mes == 12, dia == 25) |> count(ano) |> filter(n == 96) |> pull(ano)
normais <- carga |> filter(ano %in% anos_natal, mes == 12, dia %in% 9:21, dia_semana %in% 1:5)
duas_vezes <- function(d) bind_rows(d, mutate(d, q = q + 96L))
natal <- bind_rows(carga |> filter(ano %in% anos_natal, mes == 12, dia == 24),
                   carga |> filter(ano %in% anos_natal, mes == 12, dia == 25) |> mutate(q = q + 96L)) |>
  select(ano, q, natal = bt) |>
  left_join(normais |> summarise(normal = mean(bt), .by = c(ano, q)) |> duas_vezes(), by = c("ano", "q"))
media_natal <- natal |> summarise(natal = mean(natal), normal = mean(normal), .by = q) |>
  mutate(dif = natal / normal - 1) |> arrange(q)

# p5-numeros
ponta <- function(q, x) q[which.max(x)]
picos_normais <- normais |> summarise(q = ponta(q, bt), .by = data)
p5 <- list(
  anos = anos_natal, n_normais = nrow(picos_normais),
  n_normais_20h = sum(picos_normais$q %in% 80:81),
  pico = natal |> filter(q < 96) |> summarise(q = ponta(q, natal), .by = ano) |> mutate(hora = hora_q(q)),
  pico_medio = with(filter(media_natal, q < 96), ponta(q, natal)),
  pico_normal = with(filter(media_natal, q < 96), ponta(q, normal)),
  menos = media_natal |> filter(q %in% 80:96) |> slice_min(dif, n = 1),
  mais = media_natal |> filter(q %in% 96:120) |> slice_max(dif, n = 1),
  as_2h = filter(media_natal, q == 104))
p5$menos_ano <- natal |> filter(q == p5$menos$q) |> mutate(dif = natal / normal - 1)
p5$as_2h_ano <- natal |> filter(q == 104) |> mutate(dif = natal / normal - 1)

# p5-curva
horas_x <- function(de, ate, passo = 3) scale_x_continuous(
  breaks = seq(de, ate, 4 * passo), labels = \(q) paste0((q / 4) %% 24, "h"), expand = expansion(c(0.01, 0.02)))
brilho <- function(...) list(geom_line(..., linewidth = 5, alpha = 0.10), geom_line(..., linewidth = 3, alpha = 0.18))
periodo_natal <- if (length(anos_natal) > 1) paste("Média de", min(anos_natal), "a", max(anos_natal)) else as.character(anos_natal)
p5_curva <- function() {
  d <- filter(media_natal, q >= 48, q <= 120)
  v <- function(k, serie) d[[serie]][d$q == k]
  k1 <- p5$pico_medio; k2 <- p5$pico_normal; k3 <- p5$menos$q; k4 <- 104
  nota <- function(x, y, forte, fraco, h = 0) list(
    annotate("text", x = x, y = y, label = forte, family = letra_forte, size = 12 / .pt, hjust = h, vjust = 0, colour = claro),
    annotate("text", x = x, y = y - 50, label = fraco, family = letra, size = 9.5 / .pt, hjust = h, vjust = 1, colour = claro_2, lineheight = 1.05))
  ggplot(d, aes(q)) +
    geom_ribbon(aes(ymin = pmin(natal, normal), ymax = natal), fill = ouro, alpha = 0.22) +
    geom_ribbon(aes(ymin = natal, ymax = pmax(natal, normal)), fill = gelo, alpha = 0.22) +
    geom_line(aes(y = normal), colour = claro_2, linewidth = 0.8) +
    brilho(aes(y = natal), colour = ouro) + geom_line(aes(y = natal), colour = ouro, linewidth = 1.3) +
    annotate("point", x = c(k1, k3, k4), y = c(v(k1, "natal"), v(k3, "natal"), v(k4, "natal")), colour = claro, size = 2.6) +
    annotate("point", x = k2, y = v(k2, "normal"), colour = claro_2, size = 2.2) +
    nota(k1 - 2, v(k1, "natal") + 290, hora_q(k1), "pico da noite de Natal", 1) +
    nota(k2 + 2, v(k2, "normal") + 200, hora_q(k2), "pico de um dia normal") +
    nota(k3 - 2.5, v(k3, "natal") - 480, paste0(n_pt(100 * p5$menos$dif), "\u00a0%"), paste0("às ", hora_q(k3), ",\nface ao normal"), 1) +
    nota(k4 + 2, v(k4, "natal") + 260, paste0("+", n_pt(100 * p5$as_2h$dif), "\u00a0%"), "às 2 da manhã") +
    annotate("text", x = 49, y = v(52, "natal") + 210, label = "24 para 25\nde dezembro", family = letra_forte, size = 10.5 / .pt, hjust = 0, vjust = 0, lineheight = 1, colour = ouro) +
    annotate("text", x = 49, y = v(60, "normal") - 160, label = "dia útil normal\nde dezembro", family = letra, size = 10 / .pt, hjust = 0, vjust = 1, lineheight = 1.05, colour = claro_2) +
    horas_x(48, 120) +
    scale_y_continuous(limits = c(2150, 6250), breaks = seq(3000, 6000, 1000), labels = \(x) n_pt(x), expand = expansion(c(0, 0))) +
    labs(title = "Na noite de Natal, o pico\nchega uma hora mais cedo",
         subtitle = paste0("Consumo de eletricidade em baixa tensão (casas e pequenos negócios),\nem MW. ", periodo_natal, "."),
         x = NULL, y = NULL,
         caption = rodape("E-REDES (consumo total nacional)", "Dia normal: média dos dias úteis de 9 a 21 de dezembro dos mesmos anos.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank())
}

# p5-anos
p5_anos <- function() {
  d <- filter(natal, q >= 64, q <= 112)
  pk <- p5$pico |> left_join(natal, by = c("ano", "q"))
  pn <- natal |> filter(q < 96) |> slice_max(normal, n = 1, by = ano)
  ggplot(d, aes(q)) +
    geom_ribbon(aes(ymin = pmin(natal, normal), ymax = natal), fill = ouro, alpha = 0.22) +
    geom_ribbon(aes(ymin = natal, ymax = pmax(natal, normal)), fill = gelo, alpha = 0.22) +
    geom_line(aes(y = normal), colour = claro_2, linewidth = 0.7) + geom_line(aes(y = natal), colour = ouro, linewidth = 1.2) +
    geom_point(data = pk, aes(y = natal), colour = claro, size = 2.2) + geom_point(data = pn, aes(y = normal), colour = claro_2, size = 1.9) +
    geom_text(data = pk, aes(y = natal + 330, label = hora_q(q)), family = letra_forte, size = 10.5 / .pt, colour = ouro, hjust = 0.75) +
    geom_text(data = pn, aes(y = normal + 330, label = hora_q(q)), family = letra_forte, size = 10.5 / .pt, colour = claro_2, hjust = 0.1) +
    facet_wrap(~ano, ncol = 1) + horas_x(64, 112, 2) +
    scale_y_continuous(limits = c(2300, 6700), breaks = seq(3000, 6000, 1000), labels = \(x) n_pt(x), expand = expansion(c(0, 0))) +
    labs(title = paste0(c("Um ano", "Dois anos", "Três anos", "Quatro anos", "Cinco anos")[length(anos_natal)], ",\na mesma noite"),
         subtitle = "Baixa tensão, em MW. A dourado, a noite de 24 para 25 de dezembro.\nA cinzento, o dia útil normal de dezembro do mesmo ano.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "Os pontos marcam o pico de cada curva.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank(), panel.spacing.y = unit(14, "pt"))
}

# p5-diferenca
p5_diferenca <- function() {
  d <- filter(media_natal, q >= 24, q <= 120)
  r <- tibble(q = c(p5$menos$q, 104), dif = c(p5$menos$dif, p5$as_2h$dif)) |>
    mutate(rotulo = paste0(if_else(dif > 0, "+", ""), n_pt(100 * dif), "\u00a0%"))
  ggplot(d, aes(q, dif)) +
    geom_col(aes(fill = dif > 0), width = 0.82) +
    geom_hline(yintercept = 0, colour = claro_2, linewidth = 0.4) +
    geom_text(data = r, aes(label = rotulo, vjust = if_else(dif > 0, -0.7, 1.6)), family = letra_forte, size = 13 / .pt, colour = claro) +
    scale_fill_manual(values = c("TRUE" = ouro, "FALSE" = gelo), guide = "none") +
    annotate("text", x = 68, y = 0.185, label = "ao fim da tarde,\nmais do que o normal", family = letra, size = 10 / .pt, colour = claro_2, lineheight = 1.05) +
    annotate("text", x = 69, y = -0.105, label = "à hora do jantar,\nmenos", family = letra, size = 10 / .pt, colour = claro_2, lineheight = 1.05, hjust = 0.5) +
    annotate("text", x = 87, y = 0.245, label = "de madrugada,\nmais outra vez", family = letra, size = 10 / .pt, colour = claro_2, lineheight = 1.05, hjust = 0.5) +
    horas_x(24, 120) +
    scale_y_continuous(labels = \(x) paste0(if_else(round(x, 2) > 0, "+", ""), n_pt(abs(round(100 * x)) * sign(round(x, 2))), "\u00a0%"), breaks = seq(-0.2, 0.3, 0.1), limits = c(-0.23, 0.31)) +
    labs(title = paste0("Às ", hora_q(p5$menos$q), ", menos ", n_pt(-100 * p5$menos$dif), "\u00a0%.\nÀs duas da manhã, mais ", n_pt(100 * p5$as_2h$dif), "\u00a0%."),
         subtitle = paste0("Baixa tensão na noite de Natal face a um dia útil normal de dezembro,\nde 15 em 15 minutos. ", periodo_natal, "."),
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "Dia normal: média dos dias úteis de 9 a 21 de dezembro dos mesmos anos.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank())
}

# p5-dezembro
p5_dezembro <- function(a = max(anos_natal)) {
  d <- carga |> filter(ano == a, mes == 12)
  nomes <- c("dom", "seg", "ter", "qua", "qui", "sex", "sáb")
  dias <- d |> distinct(dia, dia_semana) |> mutate(r = paste0(nomes[dia_semana + 1], " ", dia))
  ggplot(d, aes(q, dia, fill = bt)) +
    geom_raster() +
    scale_fill_gradientn(colours = c("#0d1b2e", "#1f4668", "#4d7f9e", "#e0a93b", "#ffdf8c", "#fff8e4"), name = "MW",
                         labels = \(x) n_pt(x), guide = guide_colourbar(barwidth = unit(120, "pt"), barheight = unit(7, "pt"))) +
    scale_y_reverse(breaks = dias$dia, labels = dias$r, expand = expansion(0)) +
    scale_x_continuous(breaks = seq(0, 96, 16) - 0.5, labels = \(q) paste0((q + 0.5) / 4, "h"), expand = expansion(0)) +
    labs(title = paste("Dezembro de", a, "numa imagem"),
         subtitle = "Consumo em baixa tensão. Cada linha é um dia, cada coluna um quarto\nde hora. Procurem o 24, o 25 e o 31.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)")) +
    tema_noite_grafico() +
    theme(panel.grid.major = element_blank(), legend.position = "top", legend.justification = 0, legend.title.position = "left",
          legend.title = element_text(vjust = 1), axis.text.y = element_text(size = 8, hjust = 1, margin = margin(r = 4)))
}

# p5-ano-novo
anos_ano_novo <- carga |> filter(mes == 1, dia == 1) |> count(ano) |> filter(n == 96, (ano - 1) %in% carga$ano) |> pull(ano) - 1L
ano_novo <- bind_rows(carga |> filter(ano %in% anos_ano_novo, mes == 12, dia == 31) |> transmute(ano, q, bt),
                      carga |> filter((ano - 1L) %in% anos_ano_novo, mes == 1, dia == 1) |> transmute(ano = ano - 1L, q = q + 96L, bt)) |>
  left_join(normais |> summarise(normal = mean(bt), .by = c(ano, q)) |> duas_vezes(), by = c("ano", "q")) |> filter(!is.na(normal))
media_ano_novo <- ano_novo |> summarise(bt = mean(bt), normal = mean(normal), .by = q) |> mutate(dif = bt / normal - 1) |> arrange(q)
p5$ano_novo_2h <- filter(media_ano_novo, q == 104)$dif
p5$ano_novo_pico <- hora_q(with(filter(media_ano_novo, q < 96), ponta(q, bt)))
p5_ano_novo <- function() {
  d <- filter(media_ano_novo, q >= 64, q <= 124) |> left_join(select(media_natal, q, natal), by = "q")
  ggplot(d, aes(q)) +
    geom_line(aes(y = normal), colour = claro_2, linewidth = 0.8) +
    geom_line(aes(y = natal), colour = ouro, linewidth = 0.9, alpha = 0.55) +
    brilho(aes(y = bt), colour = "#e58fd0") + geom_line(aes(y = bt), colour = "#e58fd0", linewidth = 1.3) +
    annotate("text", x = 78, y = 6320, label = "31 de dezembro para 1 de janeiro", family = letra_forte, size = 10.5 / .pt, colour = "#e58fd0", hjust = 0.35) +
    annotate("text", x = 86.5, y = 3950, label = "24 para 25", family = letra, size = 10 / .pt, colour = ouro, hjust = 1) +
    annotate("text", x = 110, y = 2170, label = "dia útil normal", family = letra, size = 10 / .pt, colour = claro_2, hjust = 0.5) +
    annotate("point", x = 104, y = d$bt[d$q == 104], colour = claro, size = 2.6) +
    annotate("text", x = 105.5, y = d$bt[d$q == 104] + 260, label = paste0("+", n_pt(100 * p5$ano_novo_2h), "\u00a0% às 2 da manhã"), family = letra_forte, size = 11 / .pt, colour = claro, hjust = 0) +
    horas_x(64, 124, 2) +
    scale_y_continuous(limits = c(1950, 6500), breaks = seq(3000, 6000, 1000), labels = \(x) n_pt(x), expand = expansion(c(0, 0))) +
    labs(title = "Na passagem de ano,\na rede adormece mais tarde",
         subtitle = paste0("Consumo em baixa tensão, em MW. ", periodo_natal, "."),
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "Dia normal: média dos dias úteis de 9 a 21 de dezembro dos mesmos anos.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank())
}

# p5-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  guardar(p5_curva(), "post5_1_noite_de_natal.png")
  guardar(p5_diferenca(), "post5_2_diferenca.png")
  guardar(p5_anos(), "post5_3_tres_anos.png")
  guardar(p5_dezembro(), "post5_4_dezembro.png")
  guardar(p5_ano_novo(), "relatorio5_ano_novo.png")
}

################################################################################################
# Post 6: candeeiros, LED e lâmpadas de sódio
################################################################################################


# p6-dados
# Luminárias de iluminação pública do cadastro da E-REDES, em dezembro de 2026. O peso do LED e
# do sódio é sobre as luminárias com tecnologia conhecida. Onde mais de um quarto está por
# definir (Lisboa, Oeiras e outros), não se calcula.
pesos_lum <- function(d) d |>
  mutate(conhecidas = lum_led + lum_sodio + lum_outras, por_definir = lum_nd / lum,
         p_led = if_else(por_definir > 0.25 | conhecidas == 0, NA, lum_led / conhecidas),
         p_sodio = if_else(is.na(p_led), NA, lum_sodio / conhecidas))
freg <- ler_tratado("freguesias.csv") |>
  left_join(ler_tratado("luminarias_freguesia.csv"), by = "dtmnfr") |>
  mutate(across(starts_with(c("lum", "kw_")), \(x) coalesce(x, 0))) |> pesos_lum() |>
  mutate(razao = if_else(outro_distribuidor, NA, lum / pop),
         across(c(p_led, p_sodio), \(x) if_else(outro_distribuidor, NA, x)))
conc <- ler_tratado("concelhos.csv") |> left_join(ler_tratado("luminarias_concelho.csv"), by = "dtmn") |>
  pesos_lum() |> mutate(razao = lum / pop)
mapa_lum <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")

# p6-numeros
servidas <- filter(freg, !outro_distribuidor)
mais <- filter(servidas, lum > pop)
soma <- colSums(select(conc, starts_with(c("lum", "kw_")), conhecidas))
potencia <- tibble(tipo = c("LED", "Sódio", "Outras lâmpadas"), n = soma[c("lum_led", "lum_sodio", "lum_outras")],
                   kw = soma[c("kw_led", "kw_sodio", "kw_outras")]) |> mutate(w = 1000 * kw / n)
p6 <- list(total = soma[["lum"]], hab_por_lum = sum(conc$pop) / soma[["lum"]], p_led = soma[["lum_led"]] / soma[["conhecidas"]],
           p_nd = soma[["lum_nd"]] / soma[["lum"]], por_trocar = soma[["lum_sodio"]] + soma[["lum_outras"]],
           freg_mais = nrow(mais), area_mais = sum(mais$area_km2) / sum(servidas$area_km2), pop_mais = sum(mais$pop) / sum(servidas$pop),
           tambem_postes = sum(mais$postes > mais$pop), rho = cor(servidas$razao, servidas$postes / servidas$pop, method = "spearman"),
           w_led = potencia$w[1], w_sodio = potencia$w[2],
           conc_led = sum(conc$p_led >= 0.99, na.rm = TRUE), conc_nd = filter(conc, is.na(p_led)) |> arrange(desc(por_definir)),
           max_freg = slice_max(servidas, razao, n = 1), max_conc = slice_max(conc, razao, n = 1), min_conc = slice_min(conc, razao, n = 1))
p6$mw_a_menos <- (sum(potencia$kw[2:3]) - p6$por_trocar * p6$w_led / 1000) / 1000

# p6-vizinhos
# Que parte das diferenças entre freguesias é diferença entre concelhos, e cinco pares de vizinhos
com_led <- freg |> filter(!is.na(p_led)) |> mutate(dtmn = substr(dtmnfr, 1, 4))
media_led <- weighted.mean(com_led$p_led, com_led$conhecidas)
entre <- com_led |> summarise(m = weighted.mean(p_led, conhecidas), n = sum(conhecidas), .by = dtmn)
p6$entre_concelhos <- sum(entre$n * (entre$m - media_led)^2) / sum(com_led$conhecidas * (com_led$p_led - media_led)^2)
vizinhos <- tibble(a = c("Covilhã", "Póvoa de Varzim", "Almada", "Montijo", "Manteigas"),
                   b = c("Fundão", "Vila do Conde", "Seixal", "Alcochete", "Seia")) |>
  mutate(led_a = conc$p_led[match(a, conc$concelho)], led_b = conc$p_led[match(b, conc$concelho)])

# p6-relevo
# Altura e cor: peso das lâmpadas de sódio, por freguesia. Onde já é tudo LED, o mapa é plano e
# branco. Onde falta trocar, sobe e fica laranja.
cortes_luz <- c(0, 0.05, 0.15, 0.30, 0.50, 0.75, 1)
nomes_luz <- c("até 5 %", "5 a 15 %", "15 a 30 %", "30 a 50 %", "50 a 75 %", "mais de 75 %")
cores_luz <- c("#f2f6fb", "#f7e3c4", "#fbc98a", "#fca94f", "#f58518", "#c85a00")
sem_luz <- "#59636e"
fazer_relevo_p6 <- function(ficheiro = "figuras/_relevo_post6.png", ...) {
  v <- terra::vect(mapa_lum)
  molde <- terra::rast(terra::ext(v) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  s <- matriz_mapa(terra::rasterize(v, molde, "p_sodio"))
  k <- matrix(c("#dfe6ee", "#f2dcb8", "#fbc27a", "#ffa03c", "#ff7f0e", "#e35f00")[cut(s, cortes_luz, labels = FALSE, include.lowest = TRUE)], nrow(s))
  k[is.na(s)] <- sem_luz
  z <- s; z[is.na(z)] <- 0; z <- z + 0.05; z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 120, theta = -12, phi = 42, zoom = 0.79,
            luz_int = 230, ambiente = "#5a5a5a", ...)
}
p6_relevo <- function(ficheiro = "figuras/_relevo_post6.png") {
  leg <- tibble(nome = nomes_luz, cor = cores_luz, x = 0.035 + 0.158 * (0:5))
  tela_3d(ficheiro, noite, sobe = 0.022) +
    texto(0.035, 0.972, "Onde a noite ainda\né cor de laranja", 22, claro, letra_forte, entre = 1) +
    texto(0.035, 0.862, "Quanto mais alto e mais laranja, mais lâmpadas de sódio\npor trocar na iluminação pública. A branco, quase tudo LED.", 10.5, claro_2, entre = 1.15) +
    annotate("rect", xmin = leg$x, xmax = leg$x + 0.150, ymin = 0.136, ymax = 0.150, fill = leg$cor) +
    texto(leg$x, 0.128, leg$nome, 9, claro_2) +
    texto(0.035, 0.176, "Peso das lâmpadas de sódio, por freguesia", 10, claro, letra_forte) +
    texto(0.035, 0.092, rodape("E-REDES (iluminação pública, dez. 2026), DGT (CAOP 2025)",
      "A cinzento, freguesias sem tecnologia no cadastro ou de outro distribuidor."), 8, claro_2, entre = 1.25)
}

# p6-mapa-sodio
p6_mapa_sodio <- function() {
  mapa_lum |> mutate(classe = cut(p_sodio, cortes_luz, nomes_luz, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores_luz, nomes_luz), na.value = sem_luz, drop = FALSE, name = "Lâmpadas\nde sódio",
                      labels = \(x) ifelse(is.na(x), "sem dados", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Onde a noite ainda\né cor de laranja",
         subtitle = paste0("Peso das lâmpadas de sódio na iluminação pública, por freguesia.\nNo continente, ", pct(p6$p_led),
                           " das luminárias com tecnologia conhecida são LED."),
         caption = rodape("E-REDES (iluminação pública, dez. 2026), DGT (CAOP 2025)",
                          "Sem dados: tecnologia por definir em mais de um quarto das luminárias, ou outro distribuidor.")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

# p6-mapa-razao
p6_mapa_razao <- function() {
  cortes <- c(0, 0.1, 0.25, 0.5, 1, 2, Inf)
  nomes <- c("menos de 10", "10 a 25", "25 a 50", "50 a 100", "100 a 200", "200 ou mais")
  cores <- c("#1d2a38", "#2c4258", "#45647f", "#6f92ac", "#f2a600", "#ffe08a")
  mapa_lum |> mutate(classe = cut(razao, cortes, nomes, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), na.value = "#4a4a4a", drop = FALSE, name = "Candeeiros por\n100 habitantes",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = paste0("Em ", n_pt(p6$freg_mais), " freguesias há mais\ncandeeiros do que pessoas"),
         subtitle = paste0("A amarelo, as freguesias com mais de um candeeiro por habitante.\nSão ", pct(p6$area_mais),
                           " do território e ", pct(p6$pop_mais, 1), " da população."),
         caption = rodape("E-REDES (iluminação pública, dez. 2026), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

# p6-ranking
p6_ranking <- function(n = 12) {
  d <- conc |> filter(!is.na(p_led)) |> slice_min(p_led, n = n) |>
    mutate(falta = 1 - p_led, concelho = forcats::fct_reorder(concelho, falta))
  ggplot(d, aes(y = concelho)) +
    geom_col(aes(x = 1), fill = "#e9f0f8", width = 0.62) +
    geom_col(aes(x = falta), fill = "#f58518", width = 0.62) +
    geom_text(aes(x = falta, label = pct(falta)), family = letra_forte, size = 10.5 / .pt, hjust = 1.15, colour = noite) +
    scale_x_continuous(expand = expansion(0), labels = NULL, breaks = NULL) +
    labs(title = "Os concelhos com\nmenos luz LED",
         subtitle = paste0("A laranja, a parte das luminárias que ainda não é LED. A branco, a que já é.\nEm ", n_pt(p6$conc_led),
                           " concelhos, o LED já é 99 % ou mais."),
         x = NULL, y = NULL,
         caption = rodape("E-REDES (iluminação pública, dez. 2026)",
                          paste0("Só luminárias com tecnologia conhecida. Ficam de fora ", enumerar(p6$conc_nd$concelho), ",\nonde mais de um quarto está por definir no cadastro."))) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(size = 11, colour = claro, hjust = 1, margin = margin(r = 6)))
}

# p6-potencia
p6_potencia <- function() {
  d <- potencia |> filter(tipo != "Outras lâmpadas") |> mutate(tipo = factor(tipo, c("Sódio", "LED")))
  ggplot(d, aes(w, forcats::fct_rev(tipo))) +
    geom_col(aes(fill = tipo), width = 0.5) +
    geom_text(aes(label = paste0(n_pt(w), " W")), family = letra_forte, size = 24 / .pt, hjust = -0.12, colour = claro) +
    geom_text(aes(x = 0, label = paste0(tipo, ": ", n_pt(n), " luminárias")), family = letra, size = 11 / .pt, hjust = 0, nudge_y = 0.34, colour = claro_2) +
    annotate("text", x = 0, y = 0.42, hjust = 0, vjust = 1, family = letra, size = 11.5 / .pt, colour = claro_2, lineheight = 1.15,
             label = paste0("Ainda há ", n_pt(p6$por_trocar), " luminárias que não são LED. Com a potência\nmédia das LED, a potência instalada desceria ", n_pt(p6$mw_a_menos), " MW.")) +
    scale_fill_manual(values = c("Sódio" = "#f58518", LED = "#e9f0f8"), guide = "none") +
    scale_x_continuous(limits = c(0, 145), expand = expansion(0), labels = NULL) +
    scale_y_discrete(labels = NULL, expand = expansion(add = c(0.95, 0.5))) +
    labs(title = paste0("Um candeeiro de sódio\ntem a potência de ", n_pt(p6$w_sodio / p6$w_led, 1), " de LED"),
         subtitle = "Potência média de cada luminária da iluminação pública, em watts.",
         x = NULL, y = NULL,
         caption = rodape("E-REDES (iluminação pública, dez. 2026)", "Potência instalada a dividir pelo número de luminárias de cada tecnologia.")) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank())
}

# p6-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post6.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p6()
  guardar(p6_relevo(), "post6_1_relevo.jpg")
  guardar(p6_mapa_razao(), "post6_2_mais_candeeiros_do_que_pessoas.png")
  guardar(p6_ranking(), "post6_3_menos_led.png")
  guardar(p6_potencia(), "post6_4_potencia.png")
  guardar(p6_mapa_sodio(), "relatorio6_mapa_sodio.png")
}

################################################################################################
# Post 7: o apagão de 28 de abril de 2025
################################################################################################


# p7-dados
# A hora marca o fim de cada quarto de hora (q de 0 a 191: 28 e 29 de abril). A segunda-feira
# normal é a média de 7 e 14 de abril e de 5 e 12 de maio. A de 21 de abril, a seguir à Páscoa, fica de fora.
carga <- ler_carga()
dia_apagao <- as.Date("2025-04-28")
segundas <- as.Date(c("2025-04-07", "2025-04-14", "2025-05-05", "2025-05-12"))
niveis <- c(bt = "Baixa tensão", mt = "Média tensão", alta = "Alta e muito alta tensão")
dois_dias <- function(d) bind_rows(filter(carga, data %in% d), filter(carga, data %in% (d + 1)) |> mutate(q = q + 96L)) |>
  mutate(alta = at + mat) |> summarise(across(c(bt, mt, at, mat, alta, total), mean), .by = q) |> arrange(q)
ap <- inner_join(dois_dias(dia_apagao), dois_dias(segundas), by = "q", suffix = c("", "_n"))
recuperacao <- bind_rows(lapply(c(names(niveis), "total"), \(n) tibble(q = ap$q, nivel = n, mw = ap[[n]], parte = ap[[n]] / ap[[paste0(n, "_n")]])))

# p7-numeros
chega <- function(n, l) with(filter(recuperacao, nivel == n, q >= 48), min(q[parte >= l]))
quando <- function(q) paste0(hora_q(q), if (q >= 96) " de 29 de abril" else "")
# Nível do consumo nas horas antes do apagão (das 9:00 às 11:30), face às outras segundas-feiras
manha <- sum(ap$total[ap$q %in% 37:46]) / sum(ap$total_n[ap$q %in% 37:46])
fora <- filter(ap, q >= 47, q <= 95)
p7 <- list(antes = ap$total[ap$q == 46], meio = ap$total[ap$q == 47], depois = ap$total[ap$q == 48],
           minimo = ap |> filter(q %in% 47:95) |> slice_min(total, n = 1, with_ties = FALSE),
           meia_noite = ap$total[ap$q == 95] / ap$total_n[ap$q == 95],
           metade = sapply(c(total = "total", setNames(names(niveis), names(niveis))), chega, l = 0.5),
           manha = manha, gwh_dia = sum(ap$total[ap$q < 96]) / 4000, gwh_normal = sum(ap$total_n[ap$q < 96]) / 4000,
           a_menos = sum(fora$total_n - fora$total) / 4000, a_menos_ajustado = sum(manha * fora$total_n - fora$total) / 4000)

# p7-linhas
p7_linhas <- function(de = as.Date("2025-04-01"), ate = as.Date("2025-05-31"), altura_dia = 9) {
  d <- carga |> filter(data >= de, data <= ate) |> arrange(data, q) |>
    mutate(base = -as.integer(data - de), topo = base + altura_dia * total / 7400,
           cor = if_else(dia_semana %in% c(0, 6), "#7d6122", "#d9a238"))
  meses <- c("abr", "mai")
  eixo <- tibble(data = as.Date(c("2025-04-01", "2025-04-15", "2025-05-15", "2025-05-31"))) |>
    mutate(y = -as.integer(data - de) + altura_dia * 0.55, r = paste(format(data, "%e") |> trimws(), meses[as.integer(format(data, "%m")) - 3]))
  ye <- -as.integer(dia_apagao - de) + altura_dia * 0.55
  ggplot(d, aes(q)) +
    geom_ribbon(aes(ymin = base, ymax = topo, group = data, colour = cor), fill = noite, linewidth = 0.42, outline.type = "upper") +
    geom_line(data = filter(d, data == dia_apagao), aes(y = topo), colour = noite, linewidth = 3.4) +
    geom_line(data = filter(d, data == dia_apagao), aes(y = topo), colour = "#ffffff", linewidth = 1.35) +
    scale_colour_identity() +
    geom_text(data = eixo, aes(x = -2, y = y, label = r), family = letra, size = 9 / .pt, hjust = 1, colour = claro_2) +
    annotate("text", x = -2, y = ye, label = "28 abr", family = letra_forte, size = 11 / .pt, hjust = 1, colour = claro) +
    scale_x_continuous(breaks = seq(0, 96, 16), labels = \(q) paste0(q / 4, "h"), limits = c(-13, 97), expand = expansion(0)) +
    scale_y_continuous(expand = expansion(add = c(0.5, 0.5))) +
    labs(title = "Cada linha é um dia.\nHá um que não é como os outros.",
         subtitle = "Consumo de eletricidade em Portugal continental, em abril e maio de 2025.\nA branco, o dia do apagão.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "A altura de cada linha é o consumo, em MW. Fins de semana em tom mais escuro.")) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_blank())
}

# p7-dia
cores_nivel <- c(bt = "#ffcf5c", mt = "#f58518", alta = "#6fb1e8")
p7_dia <- function() {
  d <- ap |> filter(q <= 95) |> select(q, all_of(names(niveis))) |> pivot_longer(-q, names_to = "nivel", values_to = "mw") |>
    mutate(nivel = factor(nivel, c("alta", "mt", "bt")))
  meia <- p7$metade[["total"]]
  ggplot() +
    geom_area(data = d, aes(q, mw, fill = nivel), alpha = 0.92) +
    geom_line(data = filter(ap, q <= 95), aes(q, total_n), colour = claro, linewidth = 0.7, linetype = "42") +
    scale_fill_manual(values = cores_nivel, guide = "none") +
    annotate("text", x = c(20, 20, 20), y = c(900, 2450, 3640), label = c("Baixa tensão", "Média tensão", "Alta e muito alta"),
             family = letra_forte, size = 10 / .pt, colour = noite) +
    annotate("text", x = 62, y = 6750, label = "segunda-feira normal", family = letra, size = 10 / .pt, colour = claro) +
    annotate("segment", x = 46.2, xend = 46.2, y = 0, yend = 7450, colour = claro, linewidth = 0.4) +
    annotate("text", x = 45.2, y = 7450, label = "11:33", family = letra_forte, size = 13 / .pt, colour = claro, hjust = 1, vjust = 1) +
    annotate("text", x = 50, y = 1000, label = paste0(n_pt(p7$depois), " MW\nàs 12:00"), family = letra_forte, size = 13 / .pt, colour = claro, hjust = 0, lineheight = 1) +
    annotate("text", x = meia - 2, y = ap$total[ap$q == meia] + 420, label = paste0("metade do normal\nàs ", hora_q(meia)), family = letra, size = 10 / .pt, colour = claro_2, hjust = 1, lineheight = 1.05) +
    annotate("point", x = meia, y = ap$total[ap$q == meia], colour = claro, size = 2.4) +
    scale_x_continuous(breaks = seq(0, 96, 16), labels = \(q) paste0(q / 4, "h"), expand = expansion(c(0, 0.01))) +
    scale_y_continuous(limits = c(0, 7600), breaks = seq(2000, 6000, 2000), labels = \(x) n_pt(x), expand = expansion(0)) +
    labs(title = paste0("De ", n_pt(p7$antes), " para ", n_pt(p7$depois), " MW\nem meia hora"),
         subtitle = "Consumo de eletricidade em Portugal continental a 28 de abril de 2025,\nde 15 em 15 minutos, em MW.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "Segunda-feira normal: média de 7 e 14 de abril e de 5 e 12 de maio de 2025.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank())
}

# p7-regresso
p7_regresso <- function() {
  d <- recuperacao |> filter(nivel != "total", q >= 42, q <= 144) |> mutate(nivel = factor(nivel, names(niveis)))
  m <- tibble(nivel = factor(names(niveis), names(niveis)), q = unname(p7$metade[names(niveis)])) |>
    left_join(d, by = c("nivel", "q")) |>
    mutate(nome = paste0(c("Baixa tensão", "Média tensão", "Alta e muito alta\ntensão"), "\n", hora_q(q)), dx = c(-2.5, 2.5, 3), h = c(1, 0, 0), dy = c(0.045, 0.035, -0.075))
  ggplot(d, aes(q, parte, colour = nivel)) +
    geom_hline(yintercept = 0.5, colour = claro_2, linewidth = 0.35, linetype = "42") +
    annotate("text", x = 50, y = 0.525, label = "metade do normal", family = letra, size = 9.5 / .pt, hjust = 0, colour = claro_2) +
    geom_line(linewidth = 1.3) + geom_point(data = m, size = 3) +
    geom_text(data = m, aes(x = q + dx, y = parte + dy, label = nome, hjust = h), family = letra_forte, size = 11 / .pt, lineheight = 1.02) +
    scale_colour_manual(values = cores_nivel, guide = "none") +
    scale_x_continuous(breaks = seq(48, 144, 16), labels = \(q) paste0((q / 4) %% 24, "h"), expand = expansion(c(0.01, 0.02))) +
    scale_y_continuous(limits = c(0, 1.15), breaks = seq(0, 1, 0.25), labels = \(x) pct(x), expand = expansion(0)) +
    labs(title = "O consumo voltou primeiro às casas",
         subtitle = "Consumo por nível de tensão, em percentagem de um dia normal, de 28 para\n29 de abril de 2025. A baixa tensão são as casas e os pequenos negócios.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumo total nacional)", "Dia normal: média de 7 e 14 de abril e de 5 e 12 de maio de 2025, e dos dias seguintes.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(margin = margin(t = 5)))
}

# p7-relevo
# Quatro semanas em relevo, com o dia do apagão à frente. Cada faixa é um dia, da meia-noite (à
# esquerda) à meia-noite (à direita). Começa a 31 de março, já com a hora de verão.
quatro_semanas <- seq(as.Date("2025-03-31"), dia_apagao, by = "day")
fazer_relevo_p7 <- function(ficheiro = "figuras/_relevo_post7.png", ...) {
  d <- carga |> filter(data %in% quatro_semanas) |> arrange(data, q)
  um_dia <- function(x) approx(x$q, x$total, xout = seq(0, 95, length.out = 700), rule = 2)$y
  m <- sapply(split(d, d$data), um_dia)                 # horas x dias (o mais antigo ao fundo)
  m <- m[, rep(seq_len(ncol(m)), each = 24)]
  paleta <- grDevices::colorRampPalette(c("#7a1f1a", "#7a1f1a", "#4a3410", "#8a5f0a", "#c98a12", "#f5b93c", "#ffe29a", "#fff6dc"))(100)
  k <- matrix(paleta[pmin(100, pmax(1, ceiling(100 * m / 7600)))], nrow(m))
  relevo_3d(m, k, ficheiro, exagero = 270, theta = -18, phi = 36, zoom = 0.94, luz_dir = 230, luz_int = 300, ambiente = "#5f5f5f", ...)
}
p7_relevo <- function(ficheiro = "figuras/_relevo_post7.png") {
  tela_3d(ficheiro, noite, sobe = -0.045) +
    texto(0.575, 0.262, "28 de abril,\n11:33", 11, claro, letra_forte, h = 1, entre = 1.05) +
    texto(0.035, 0.972, "Quatro semanas de eletricidade\ne, no fim, o apagão", 20, claro, letra_forte, entre = 1) +
    texto(0.035, 0.868, "Consumo em Portugal continental, de 31 de março a 28 de abril de 2025.\nCada faixa é um dia, da meia-noite à meia-noite. À frente, o dia 28.", 10.5, claro_2, entre = 1.15) +
    texto(0.035, 0.098, rodape("E-REDES (consumo total nacional)", "A altura é o consumo em cada quarto de hora. Os vales são os fins de semana e os feriados."), 8, claro_2, entre = 1.25)
}

# p7-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post7.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p7()
  guardar(p7_relevo(), "post7_1_relevo.jpg")
  guardar(p7_dia(), "post7_2_o_dia.png")
  guardar(p7_linhas(), "post7_3_cada_linha_um_dia.png")
  guardar(p7_regresso(), "post7_4_regresso.png")
}

################################################################################################
# Post 8: agosto nas aldeias
################################################################################################


# p8-dados
# Índice de agosto: consumo diário em baixa tensão em agosto, com a média de julho e setembro
# igual a 100. É a mediana de cinco verões, de 2021 a 2025, por freguesia (divisão de 2021, a dos Censos).
# Julho e setembro servem de comparação para separar agosto do calor e da rega.
agosto <- ler_tratado("agosto_freguesia.csv") |>
  mutate(dtmn = substr(dtmnfr21, 1, 4),
         indice = if_else(outro_distribuidor, NA, indice), sem_residentes = vagos_ou_secundarios / (habituais + vagos_ou_secundarios))
mapa_ago <- ler_limites("freguesias_2021") |> left_join(agosto, by = "dtmnfr21")
linhas_conc <- mapa_ago |> group_by(dtmn) |> summarise(.groups = "drop")
bt_conc <- ler_tratado("consumo_bt_concelho_mes.csv") |> left_join(ler_tratado("concelhos.csv") |> select(dtmn, concelho, pop), by = "dtmn")

# p8-numeros
v <- filter(agosto, !is.na(indice))
dias_no_mes <- function(a, m) as.integer(format(seq(as.Date(sprintf("%d-%02d-01", a, m)), by = "month", length.out = 2)[2] - 1, "%d"))
conc_ago <- bt_conc |> filter(ano %in% 2021:2025, mes %in% 7:9) |>
  mutate(dia = kwh / c(31, 31, 30)[mes - 6]) |> select(-kwh) |> pivot_wider(names_from = mes, values_from = dia, names_prefix = "m") |>
  summarise(indice = 100 * median(m8 / ((m7 + m9) / 2)), .by = c(dtmn, concelho, pop))
p8 <- list(total = 100 * sum(v$kwh_dia_agosto) / sum(v$kwh_dia_julset), n = nrow(v),
           desce = sum(v$indice < 100), pop_desce = sum(v$pop[v$indice < 100]) / sum(v$pop),
           sobe10 = sum(v$indice >= 110), pop_sobe10 = sum(v$pop[v$indice >= 110]) / sum(v$pop),
           sobe25 = sum(v$indice >= 125), rho = cor(v$indice, v$sem_residentes, method = "spearman"),
           topo = v |> filter(pop >= 100) |> slice_max(indice, n = 10), topo_conc = slice_max(conc_ago, indice, n = 10), fundo_conc = slice_min(conc_ago, indice, n = 10))
anos_i <- v |> select(starts_with("indice_")) |> as.matrix()
p8$entre_anos <- range(cor(anos_i, method = "spearman", use = "pairwise")[lower.tri(diag(5))])

# p8-mapa
cortes_a <- c(0, 95, 98, 102, 105, 110, 120, Inf)
nomes_a <- c("desce mais de 5 %", "desce 2 a 5 %", "quase igual", "sobe 2 a 5 %", "sobe 5 a 10 %", "sobe 10 a 20 %", "sobe mais de 20 %")
cores_a <- c("#2f6fa8", "#8fb8d8", "#efece6", "#fbd9b0", "#f9a95b", "#ea6d1f", "#9c2f08")
p8_mapa <- function() {
  mapa_ago |> mutate(classe = cut(indice, cortes_a, nomes_a, right = FALSE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = linhas_conc, fill = NA, colour = "white", linewidth = 0.12) +
    geom_sf(data = ler_limites("continente"), fill = NA, colour = "#a89a92", linewidth = 0.22) +
    scale_fill_manual(values = setNames(cores_a, nomes_a), na.value = "#bdbdbd", drop = FALSE, name = "Consumo em agosto",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Em agosto, a eletricidade\ntambém vai à terra",
         subtitle = "Consumo diário em baixa tensão (casas e pequenos negócios) em agosto,\nface à média de julho e setembro. Mediana de 2021 a 2025, por freguesia.",
         caption = rodape("E-REDES (consumos mensais), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1.02, 0.02), legend.justification = c(1, 0))
}

# p8-relevo
# A altura só mostra o que sobe em agosto. O que desce fica no nível do chão, a azul.
fazer_relevo_p8 <- function(ficheiro = "figuras/_relevo_post8.png", ...) {
  tv <- terra::vect(mapa_ago)
  molde <- terra::rast(terra::ext(tv) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(tv, molde)))
  i <- matriz_mapa(terra::rasterize(tv, molde, "indice"))
  k <- matrix(cores_a[cut(i, cortes_a, labels = FALSE, right = FALSE)], nrow(i)); k[is.na(i)] <- "#bdbdbd"
  z <- pmax(i - 100, 0); z[is.na(z)] <- 0; z <- z + 1.5; z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 170, theta = -10, phi = 45, zoom = 0.80, luz_int = 250, ...)
}
p8_relevo <- function(ficheiro = "figuras/_relevo_post8.png") {
  tela_3d(ficheiro, sobe = 0.0) +
    texto(0.035, 0.972, "Onde agosto\nse faz notar", 22, familia = letra_forte, entre = 1) +
    texto(0.035, 0.865, "A altura é a subida do consumo de eletricidade em agosto,\nface à média de julho e setembro. A azul, onde desce.", 10.5, tinta_2, entre = 1.15) +
    texto(0.035, 0.098, rodape("E-REDES (consumos mensais), INE (Censos 2021)",
      "Baixa tensão, mediana de 2021 a 2025, por freguesia."), 8, tinta_2, entre = 1.25)
}

# p8-casas
cortes_v <- c(0, 0.15, 0.25, 0.35, 0.45, 0.55, 0.65, 1.01)
nomes_v <- c("menos de 15 %", "15 a 25 %", "25 a 35 %", "35 a 45 %", "45 a 55 %", "55 a 65 %", "65 % ou mais")
por_casas <- v |> mutate(classe = cut(sem_residentes, cortes_v, nomes_v, right = FALSE)) |>
  summarise(freguesias = n(), pop = sum(pop), i = 100 * sum(kwh_dia_agosto) / sum(kwh_dia_julset),
            q1 = quantile(indice, 0.25), q3 = quantile(indice, 0.75), .by = classe) |> arrange(classe)
p8_casas <- function() {
  ggplot(por_casas, aes(i, forcats::fct_rev(classe))) +
    geom_vline(xintercept = 100, colour = tinta_2, linewidth = 0.4, linetype = "42") +
    annotate("text", x = 99.5, y = 1, label = "igual a julho\ne setembro", family = letra, size = 9 / .pt, hjust = 1, colour = tinta_2, lineheight = 1.05) +
    geom_segment(aes(x = q1, xend = q3, yend = forcats::fct_rev(classe)), colour = rampa$autoconsumo[2], linewidth = 4, lineend = "round") +
    geom_point(size = 4, colour = "#ea6d1f") +
    geom_text(aes(label = paste0(if_else(i >= 100, "+", ""), n_pt(i - 100, 1), "\u00a0%"), hjust = if_else(i < 100, 0.95, 0.5)), family = letra_forte, size = 11 / .pt, vjust = -1.15, colour = tinta) +
    scale_x_continuous(breaks = c(95, 100, 105, 110, 115, 120), labels = \(x) paste0(if_else(x > 100, "+", ""), n_pt(x - 100), "\u00a0%"), limits = c(94, 122), expand = expansion(0)) +
    scale_y_discrete(expand = expansion(add = c(0.6, 0.75))) +
    labs(title = "Mais casas sem residentes,\nmais agosto",
         subtitle = "Subida do consumo em agosto, conforme a parte das casas da freguesia que\nestá vaga ou é de segunda residência.",
         x = NULL, y = "Casas vagas ou de segunda residência",
         caption = rodape("E-REDES (consumos mensais), INE (Censos 2021)", "Ponto: conjunto das freguesias do grupo. Barra: metade central das freguesias. 2021 a 2025.")) +
    tema_grafico() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(hjust = 1, margin = margin(r = 5)))
}

# p8-perfis
# Quatro concelhos com quatro verões diferentes, mês a mês (média diária do ano igual a 100)
quatro <- c("Sabugal", "Albufeira", "Golegã", "Porto")
perfis <- bt_conc |> filter(concelho %in% quatro, ano %in% 2021:2025) |>
  mutate(dia = kwh / mapply(dias_no_mes, ano, mes)) |> summarise(dia = mean(dia), .by = c(concelho, mes)) |>
  mutate(i = 100 * dia / mean(dia), .by = concelho) |> mutate(concelho = factor(concelho, quatro)) |> arrange(concelho, mes)
p8_perfis <- function() {
  notas <- c(Sabugal = "a raia: inverno e agosto", Albufeira = "a praia: pico em agosto",
             "Golegã" = "a lezíria: pico em julho", Porto = "a cidade: mínimo em agosto")
  d <- perfis |> mutate(painel = factor(paste0(concelho, "\n", notas[as.character(concelho)]), paste0(quatro, "\n", notas[quatro])))
  ggplot(d, aes(mes, i)) +
    geom_hline(yintercept = 100, colour = tinta_2, linewidth = 0.35, linetype = "42") +
    geom_line(colour = "#b9b2ab", linewidth = 1) + geom_point(aes(colour = mes == 8, size = mes == 8)) +
    geom_text(data = filter(d, mes == 8), aes(label = n_pt(i), hjust = if_else(concelho == "Golegã", 0.05, 0.5)), family = letra_forte, size = 12 / .pt, vjust = -0.9, colour = "#ea6d1f") +
    facet_wrap(~painel, ncol = 2, scales = "free_y") +
    scale_colour_manual(values = c("TRUE" = "#ea6d1f", "FALSE" = "#8d857d"), guide = "none") + scale_size_manual(values = c("TRUE" = 3.6, "FALSE" = 1.6), guide = "none") +
    scale_x_continuous(breaks = c(1, 4, 8, 12), labels = c("jan", "abr", "ago", "dez"), expand = expansion(add = 0.5)) +
    scale_y_continuous(labels = \(x) n_pt(x), expand = expansion(c(0.08, 0.20))) +
    labs(title = "Quatro concelhos,\nquatro verões",
         subtitle = "Consumo diário em baixa tensão, mês a mês. Média do ano igual a 100.\nA laranja, agosto.",
         x = NULL, y = NULL, caption = rodape("E-REDES (consumos mensais)", "Média de 2021 a 2025. Cada gráfico tem a sua escala.")) +
    tema_grafico() + theme(panel.grid.major.x = element_blank(), panel.spacing = unit(18, "pt"), strip.text = element_text(size = 10.5, lineheight = 1.1))
}

# p8-robustez
# O índice dos concelhos com outra referência (maio, junho, setembro e outubro, sem julho) e no
# verão de 2026, que ainda não entra na mediana. E a mediana das freguesias, ano a ano.
dias_verao <- c(31, 30, 31, 31, 30, 31)                       # de maio a outubro
verao_conc <- bt_conc |> filter(ano %in% 2021:2026, mes %in% 5:10) |> mutate(dia = kwh / dias_verao[mes - 4]) |> select(-kwh) |>
  pivot_wider(names_from = mes, values_from = dia, names_prefix = "m") |>
  mutate(julset = 100 * m8 / ((m7 + m9) / 2), outra = 100 * m8 / ((m5 + m6 + m9 + m10) / 4))
robustez <- verao_conc |> filter(ano <= 2025) |> summarise(julset = median(julset), outra = median(outra), .by = c(dtmn, concelho)) |>
  left_join(verao_conc |> filter(ano == 2026) |> select(dtmn, i2026 = julset), by = "dtmn")
p8$rho_outra <- cor(robustez$julset, robustez$outra, method = "spearman")
p8$rho_2026 <- cor(robustez$julset, robustez$i2026, method = "spearman")
por_ano <- v |> mutate(grupo = case_when(sem_residentes < 0.25 ~ "poucas", sem_residentes >= 0.55 ~ "muitas")) |> filter(!is.na(grupo)) |>
  pivot_longer(starts_with("indice_"), names_to = "ano", names_prefix = "indice_", values_to = "i") |>
  summarise(i = median(i), .by = c(grupo, ano)) |> pivot_wider(names_from = grupo, values_from = i) |> arrange(ano)

# p8-gravar
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post8.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p8()
  guardar(p8_mapa(), "post8_1_mapa.png")
  guardar(p8_relevo(), "post8_2_relevo.jpg")
  guardar(p8_casas(), "post8_3_casas.png")
  guardar(p8_perfis(), "post8_4_perfis.png")
}
