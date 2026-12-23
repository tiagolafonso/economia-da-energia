# Post 8: agosto nas aldeias, visto pelo consumo de eletricidade.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p8-dados ----
# Índice de agosto: consumo diário em baixa tensão em agosto, com a média de julho e setembro
# igual a 100. É a mediana de cinco verões, de 2021 a 2025, por freguesia (divisão de 2021, a dos Censos).
# Julho e setembro servem de comparação para separar agosto do calor e da rega.
agosto <- ler_tratado("agosto_freguesia.csv") |>
  mutate(dtmn = substr(dtmnfr21, 1, 4),
         indice = if_else(outro_distribuidor, NA, indice), sem_residentes = vagos_ou_secundarios / (habituais + vagos_ou_secundarios))
mapa_ago <- ler_limites("freguesias_2021") |> left_join(agosto, by = "dtmnfr21")
linhas_conc <- mapa_ago |> group_by(dtmn) |> summarise(.groups = "drop")
bt_conc <- ler_tratado("consumo_bt_concelho_mes.csv") |> left_join(ler_tratado("concelhos.csv") |> select(dtmn, concelho, pop), by = "dtmn")

## ---- p8-numeros ----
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

## ---- p8-mapa ----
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

## ---- p8-relevo ----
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

## ---- p8-casas ----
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

## ---- p8-perfis ----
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

## ---- p8-robustez ----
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

## ---- p8-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post8.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p8()
  guardar(p8_mapa(), "post8_1_mapa.png")
  guardar(p8_relevo(), "post8_2_relevo.jpg")
  guardar(p8_casas(), "post8_3_casas.png")
  guardar(p8_perfis(), "post8_4_perfis.png")
}
