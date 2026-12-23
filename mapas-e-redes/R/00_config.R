# 00_config.R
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
