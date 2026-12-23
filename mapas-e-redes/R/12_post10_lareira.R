# Post 10: onde a casa ainda se aquece à lareira.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p10-dados ----
# Censos 2021: o aquecimento que cada alojamento de residência habitual usa com mais frequência. A
# lareira junta a aberta e a que tem recuperador de calor. Os Censos não dizem o que se queima nela.
tipos <- c(lar = "lareira", central = "aquecimento central", moveis = "aparelhos móveis", fixos = "aparelhos fixos", nenhum = "nenhum")
aq <- ler_tratado("aquecimento_freguesia.csv") |>
  mutate(dtmn = substr(dtmnfr21, 1, 4), lar = lareira + recuperador, p_lar = lar / total, p_nenhum = nenhum / total)
aq$principal <- names(tipos)[max.col(as.matrix(aq[names(tipos)]), ties.method = "first")]
mapa_aq <- ler_limites("freguesias_2021") |> left_join(aq, by = "dtmnfr21")
linhas_aq <- mapa_aq |> group_by(dtmn) |> summarise(.groups = "drop")
aq11 <- ler_tratado("aquecimento_2011_continente.csv")

## ---- p10-numeros ----
soma_aq <- colSums(aq[c("total", names(tipos))])
conc_aq <- aq |> summarise(across(all_of(c("pop", "total", names(tipos))), sum), .by = c(dtmn, concelho)) |>
  mutate(across(all_of(names(tipos)), \(x) x / total))
por_tipo <- aq |> filter(!outro_distribuidor) |>
  summarise(freguesias = n(), pop = sum(pop), sobe = sum(kwh_dia_inverno) / sum(kwh_dia_meia) - 1, mediana = median(indice_inverno) / 100 - 1,
            q1 = quantile(indice_inverno, 0.25) / 100 - 1, q3 = quantile(indice_inverno, 0.75) / 100 - 1, .by = principal) |> filter(freguesias > 10)
queima <- aq11 |> filter(grepl("lareira|recuperador", aquecimento)) |>
  summarise(lenha = sum(alojamentos[grepl("Madeira", energia)]), total = sum(alojamentos[energia == "Total"]))
p10 <- list(casas = soma_aq[["total"]], partes = soma_aq[names(tipos)] / soma_aq[["total"]],
            maioria = sum(aq$p_lar > 0.5), pop_maioria = sum(aq$pop[aq$p_lar > 0.5]) / sum(aq$pop),
            principal = count(aq, principal, wt = NULL) |> left_join(summarise(aq, pop = sum(pop), .by = principal), by = "principal") |> mutate(p_pop = pop / sum(pop)),
            mais_lar = slice_max(conc_aq, lar, n = 10), menos_lar = slice_min(conc_aq, lar, n = 10), mais_nada = slice_max(conc_aq, nenhum, n = 10),
            freg_lar = aq |> filter(total >= 50) |> slice_max(p_lar, n = 3), lenha_2011 = queima$lenha / queima$total,
            nenhum_2011 = aq11$alojamentos[aq11$aquecimento == "Nenhum" & aq11$energia == "Total"] / aq11$alojamentos[aq11$aquecimento == "Total" & aq11$energia == "Total"],
            sobe = sum(aq$kwh_dia_inverno, na.rm = TRUE) / sum(aq$kwh_dia_meia, na.rm = TRUE) - 1)

## ---- p10-relevo ----
# Altura e cor: parte das casas que se aquecem sobretudo à lareira, por freguesia
cortes_lar <- c(0, 0.10, 0.20, 0.35, 0.50, 0.65, 1)
nomes_lar <- c("até 10 %", "10 a 20 %", "20 a 35 %", "35 a 50 %", "50 a 65 %", "mais de 65 %")
cores_lar <- c("#2b2024", "#56261f", "#8c351a", "#c64e14", "#f98a2b", "#ffd27a")
fazer_relevo_p10 <- function(ficheiro = "figuras/_relevo_post10.png", ...) {
  tv <- terra::vect(mapa_aq)
  molde <- terra::rast(terra::ext(tv) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(tv, molde)))
  s <- matriz_mapa(terra::rasterize(tv, molde, "p_lar"))
  k <- matrix(cores_lar[cut(s, cortes_lar, labels = FALSE, include.lowest = TRUE)], nrow(s))
  z <- s; z[is.na(z)] <- 0; z <- z + 0.03; z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 110, theta = -12, phi = 42, zoom = 0.86,
            luz_int = 260, ambiente = "#5f5f5f", ...)
}
p10_relevo <- function(ficheiro = "figuras/_relevo_post10.png") {
  leg <- tibble(nome = nomes_lar, cor = cores_lar, x = 0.035 + 0.158 * (0:5))
  tela_3d(ficheiro, noite, sobe = 0.004) +
    texto(0.035, 0.972, "Onde a casa ainda\nse aquece à lareira", 22, claro, letra_forte, entre = 1) +
    texto(0.035, 0.862, "Quanto mais alto e mais aceso, mais casas têm na lareira, aberta ou com\nrecuperador de calor, o aquecimento que mais usam.", 10.5, claro_2, entre = 1.15) +
    texto(0.035, 0.158, "Casas que se aquecem sobretudo à lareira, por freguesia", 10, claro, letra_forte) +
    annotate("rect", xmin = leg$x, xmax = leg$x + 0.150, ymin = 0.118, ymax = 0.132, fill = leg$cor) +
    texto(leg$x, 0.110, leg$nome, 9, claro_2) +
    texto(0.035, 0.074, rodape("INE (Censos 2021), DGT (CAOP 2025)", "Alojamentos de residência habitual."), 8, claro_2, entre = 1.25)
}

## ---- p10-principal ----
cores_aq <- c(lar = "#f26b21", central = "#8f7be8", moveis = "#35a7a0", fixos = "#6b5d52", nenhum = "#c9ced6")
p10_principal <- function() {
  nomes <- c("lareira", "aquecimento central", "aparelhos móveis", "não usa nenhum")
  mapa_aq |> mutate(classe = factor(principal, c("lar", "central", "moveis", "nenhum"), nomes)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = linhas_aq, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores_aq[c("lar", "central", "moveis", "nenhum")], nomes), na.value = cores_aq[["fixos"]], breaks = nomes, name = "O mais usado",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "O que aquece a casa\nem cada freguesia",
         subtitle = paste0("O aquecimento mais usado em cada freguesia. No conjunto do continente,\n", pct(p10$partes[["nenhum"]]),
                           " das casas não usam nenhum e ", pct(p10$partes[["lar"]]), " usam sobretudo a lareira."),
         caption = rodape("INE (Censos 2021), DGT (CAOP 2025)", "Lareira aberta ou com recuperador de calor. Aparelhos móveis: aquecedores elétricos, a gás e outros.")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p10-concelhos ----
p10_concelhos <- function() {
  quais <- c("Pampilhosa da Serra", "Penamacor", "Vinhais", "Covilhã", "Vila Nova de Paiva", "Bragança", "Campo Maior", "Peniche", "Porto", "Lisboa")
  d <- conc_aq |> filter(concelho %in% quais) |> pivot_longer(all_of(names(tipos)), names_to = "tipo", values_to = "p") |>
    mutate(meio = cumsum(p) - p / 2, .by = concelho) |> mutate(concelho = factor(concelho, rev(quais)), tipo = factor(tipo, rev(names(tipos))))
  ggplot(d, aes(p, concelho, fill = tipo)) + geom_col(width = 0.7, colour = noite, linewidth = 0.5) +
    geom_text(data = filter(d, p >= 0.1), aes(meio, concelho, label = n_pt(100 * p)), family = letra_forte, size = 10 / .pt, colour = noite) +
    scale_fill_manual(values = cores_aq, breaks = names(tipos), labels = c("lareira", "central", "aparelhos móveis", "aparelhos fixos", "nenhum"), name = NULL,
                      guide = guide_legend(nrow = 1, keyheight = unit(9, "pt"), keywidth = unit(11, "pt"))) +
    scale_x_continuous(expand = expansion(0), labels = NULL, breaks = NULL) +
    labs(title = "Da lareira da serra\nao «não uso nada» da costa",
         subtitle = "Aquecimento que cada casa usa com mais frequência, em dez concelhos.\nPercentagem dos alojamentos de residência habitual.",
         x = NULL, y = NULL, caption = rodape("INE (Censos 2021)", "Lareira aberta ou com recuperador de calor. Só se escrevem os valores a partir de 10 %.")) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(size = 11, colour = claro, hjust = 1, margin = margin(r = 6)),
                                 legend.position = "top", legend.justification = 0, legend.location = "plot", legend.key.spacing.x = unit(7, "pt"), legend.margin = margin(b = 4))
}

## ---- p10-inverno ----
p10_inverno <- function() {
  nomes <- c(central = "aquecimento\ncentral", moveis = "aparelhos\nmóveis", lar = "lareira", nenhum = "nenhum")
  d <- por_tipo |> mutate(nome = factor(nomes[principal], rev(nomes)))
  ggplot(d, aes(sobe, nome)) +
    geom_segment(aes(x = q1, xend = q3, yend = nome, colour = principal), linewidth = 5, alpha = 0.38, lineend = "round") +
    geom_point(aes(colour = principal), size = 5) +
    geom_text(aes(label = paste0("+", pct(sobe))), family = letra_forte, size = 14 / .pt, vjust = -1.15, colour = claro) +
    scale_colour_manual(values = cores_aq, guide = "none") +
    scale_x_continuous(breaks = c(0.1, 0.2, 0.3), labels = \(x) paste0("+", pct(x)), limits = c(0.1, 0.36), expand = expansion(0)) +
    scale_y_discrete(expand = expansion(add = c(0.6, 0.8))) +
    labs(title = "E a eletricidade, quanto\nsobe no inverno?",
         subtitle = "Subida do consumo em baixa tensão no inverno, conforme o aquecimento\nmais usado na freguesia.",
         x = "Dezembro a fevereiro face a abril, maio e outubro", y = NULL,
         caption = rodape("E-REDES (consumos mensais), INE (Censos 2021)", "Ponto: conjunto do grupo. Barra: metade central das freguesias. Invernos de 2021 a 2025.")) +
    tema_noite_grafico() + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 11, colour = claro, hjust = 1, lineheight = 1.05, margin = margin(r = 8)))
}

## ---- p10-mapa-nenhum ----
p10_mapa_nenhum <- function() {
  cortes <- c(0, 0.10, 0.20, 0.30, 0.40, 1)
  nomes <- c("até 10 %", "10 a 20 %", "20 a 30 %", "30 a 40 %", "mais de 40 %")
  cores <- c("#1f2a36", "#36506a", "#5f86a8", "#9fc0db", "#eaf3fb")
  mapa_aq |> mutate(classe = cut(p_nenhum, cortes, nomes, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = linhas_aq, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), drop = FALSE, name = "Casas que não usam\naquecimento",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Onde a casa\nnão se aquece",
         subtitle = paste0("Casas de residência habitual sem nenhum aquecimento, por freguesia.\nNo conjunto do continente são ", pct(p10$partes[["nenhum"]]), "."),
         caption = rodape("INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p10-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post10.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p10()
  guardar(p10_relevo(), "post10_1_relevo.jpg")
  guardar(p10_principal(), "post10_2_aquecimento_mais_usado.png")
  guardar(p10_concelhos(), "post10_3_dez_concelhos.png")
  guardar(p10_inverno(), "post10_4_inverno.png")
  guardar(p10_mapa_nenhum(), "relatorio10_mapa_sem_aquecimento.png")
}
