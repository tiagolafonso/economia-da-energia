# 06_post4_postes.R
# Post 4: Portugal continental desenhado pelos postes (apoios) da rede de baixa tensão.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p4-dados ----
freg <- ler_tratado("freguesias.csv") |>
  mutate(razao = if_else(outro_distribuidor, NA, postes / pop))
conc <- ler_tratado("concelhos.csv") |> mutate(razao = postes / pop, por_km2 = postes / area_km2)
mapa_postes <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")
postes_250 <- terra::rast("dados/tratados/postes_250m.tif")
recortes <- ler_tratado("postes_recortes.csv")

## ---- p4-numeros ----
mais <- filter(freg, postes > pop)
p4 <- list(total = sum(freg$postes), pop = sum(freg$pop), por_poste = sum(freg$pop) / sum(freg$postes),
           freg_mais = nrow(mais), pop_mais = sum(mais$pop) / sum(freg$pop),
           area_mais = sum(mais$area_km2) / sum(freg$area_km2),
           max = slice_max(conc, razao, n = 1), min = slice_min(conc, razao, n = 1),
           max_freg = slice_max(freg, razao, n = 1),
           denso = slice_max(conc, por_km2, n = 1))

## ---- p4-estilo ----
noite <- "#0b0f14"; claro <- "#f3efe6"; claro_2 <- "#a9b0b8"
rampa_postes <- c("#33270b", "#6b4d0b", "#a87608", "#f2a600", "#ffcf5c", "#fff4d6")
tema_noite <- function() {
  tema_base(noite, claro, claro_2) +
    theme(legend.title = element_text(colour = claro), legend.text = element_text(colour = claro_2))
}

## ---- p4-pontos ----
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

## ---- p4-relevo ----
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

## ---- p4-razao ----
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

## ---- p4-recortes ----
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

## ---- p4-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post4.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p4()
  guardar(p4_pontos(), "post4_1_postes.png")
  guardar(p4_relevo(), "post4_2_relevo.jpg")
  guardar(p4_razao(), "post4_3_mais_postes_do_que_pessoas.png")
  guardar(p4_recortes(), "post4_4_recortes.png")
}
