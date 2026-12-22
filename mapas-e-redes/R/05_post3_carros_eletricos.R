# 05_post3_carros_eletricos.R
# Post 3: pontos de ligação para carregar carros elétricos, comparados com o autoconsumo.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p3-dados ----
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

## ---- p3-numeros ----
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

## ---- p3-relevo ----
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

## ---- p3-densidade ----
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

## ---- p3-dispersao ----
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

## ---- p3-indice ----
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

## ---- p3-vazios ----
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

## ---- p3-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post3.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p3()
  guardar(p3_relevo(), "post3_1_relevo.jpg")
  guardar(p3_densidade(), "post3_2_densidade.png")
  guardar(p3_indice(), "post3_3_indice.png")
  guardar(p3_vazios(), "post3_4_vazios.png")
  guardar(p3_dispersao(), "relatorio3_dispersao.png")
}
