# 03_post1_populacao_autoconsumo.R
# Post 1: onde vive a gente e onde está o autoconsumo.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p1-dados ----
freg <- ler_tratado("freguesias.csv") |>
  mutate(densidade = pop / area_km2,
         taxa = if_else(outro_distribuidor, NA, 1000 * upac_n / pop))
mapa_freg <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")
contorno <- ler_limites("continente")
servidas <- filter(freg, !outro_distribuidor)

## ---- p1-numeros ----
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

## ---- p1-relevo ----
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

## ---- p1-relevo-figura ----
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

## ---- p1-mapa ----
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

## ---- p1-densidade ----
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

## ---- p1-manchas ----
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

## ---- p1-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post1.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p1()
  guardar(p1_relevo(), "post1_1_relevo.jpg")
  guardar(p1_mapa(), "post1_2_mapa.png")
  guardar(p1_densidade(), "post1_3_densidade.png")
  guardar(p1_manchas(), "relatorio1_manchas.png")
}
