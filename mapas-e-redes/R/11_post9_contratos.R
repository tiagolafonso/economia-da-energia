# Post 9: mais contratos de luz do que pessoas.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p9-dados ----
# Contratos domésticos ativos na E-REDES, em novembro de 2026, face aos residentes dos Censos 2021.
# Os postes e os candeeiros são os dos relatórios 4 e 6.
freg <- ler_tratado("freguesias.csv") |>
  left_join(ler_tratado("luminarias_freguesia.csv") |> select(dtmnfr, lum), by = "dtmnfr") |>
  mutate(lum = coalesce(lum, 0), razao = if_else(outro_distribuidor, NA, cpe_dom / pop),
         mais = if_else(outro_distribuidor, NA, (postes > pop) + (lum > pop) + (cpe_dom > pop)))
mapa_cont <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")
# Contratos em baixa tensão normal, com e sem contador inteligente
emi_mes <- ler_tratado("contadores_concelho_mes.csv") |> mutate(data = as.Date(data), antigo = sem / (com + sem))
emi_freg <- ler_tratado("contadores_freguesia.csv") |> mutate(antigo = sem / (com + sem)) |>
  left_join(select(freg, dtmnfr, freguesia, concelho), by = "dtmnfr")

## ---- p9-numeros ----
servidas <- filter(freg, !outro_distribuidor)
mais_cont <- filter(servidas, cpe_dom > pop)
tres <- filter(servidas, mais == 3)
conc_cont <- servidas |> mutate(dtmn = substr(dtmnfr, 1, 4)) |>
  summarise(across(c(pop, familias, aloj, cpe_dom), sum), .by = c(dtmn, concelho)) |> mutate(razao = cpe_dom / pop)
emi_pais <- emi_mes |> summarise(com = sum(com), sem = sum(sem), .by = data) |> arrange(data) |> mutate(p = com / (com + sem))
p9 <- list(contratos = sum(servidas$cpe_dom), por_casa = sum(servidas$cpe_dom) / sum(servidas$aloj),
           por_familia = sum(servidas$cpe_dom) / sum(servidas$familias), hab_por_contrato = sum(servidas$pop) / sum(servidas$cpe_dom),
           n = nrow(mais_cont), pop = sum(mais_cont$pop) / sum(servidas$pop), area = sum(mais_cont$area_km2) / sum(servidas$area_km2),
           tres = nrow(tres), pop_tres = sum(tres$pop), p_pop_tres = sum(tres$pop) / sum(servidas$pop),
           area_tres = sum(tres$area_km2) / sum(servidas$area_km2), distritos_tres = count(tres, distrito, sort = TRUE),
           rho_casas = cor(servidas$razao, servidas$aloj / servidas$pop, method = "spearman"),
           topo = servidas |> filter(pop >= 100) |> slice_max(razao, n = 10), conc = filter(conc_cont, cpe_dom > pop) |> arrange(desc(razao)),
           aldeia = filter(servidas, freguesia == "Piódão"), emi_ini = slice_head(emi_pais, n = 1), emi_fim = slice_tail(emi_pais, n = 1),
           ultimas = slice_max(emi_freg, antigo, n = 3), sem_antigos = sum(emi_freg$sem == 0))

## ---- p9-aldeia ----
# Um ponto por cada pessoa, contrato, poste ou candeeiro da freguesia. Os pontos dispõem-se em
# espiral, com o ângulo de ouro, para que a área de cada círculo seja proporcional ao número.
p9_aldeia <- function() {
  a <- p9$aldeia
  g <- tibble(grupo = 1:4, n = c(a$pop, a$cpe_dom, a$postes, a$lum),
              nome = c("pessoas", "contratos domésticos\nde eletricidade", "postes de\nbaixa tensão", "candeeiros"),
              tom = c("#5aa9ff", "#ff7ac6", "#aeb8c2", ouro), cx = c(1.3, 3.95, 1.3, 3.95), cy = c(4.32, 4.32, 1.60, 1.60))
  p <- g |> reframe(i = seq_len(n), .by = c(grupo, tom, cx, cy)) |>
    mutate(r = 0.0365 * sqrt(i - 0.5), t = i * pi * (3 - sqrt(5)), x = cx + r * cos(t), y = cy + r * sin(t))
  ggplot(p, aes(x, y)) + geom_point(aes(colour = tom), size = 0.9, shape = 16) + scale_colour_identity() +
    geom_text(data = g, aes(cx, cy - 1.0, label = n_pt(n)), family = letra_forte, size = 23 / .pt, colour = claro, vjust = 1) +
    geom_text(data = g, aes(cx, cy - 1.34, label = nome), family = letra, size = 11 / .pt, colour = claro_2, vjust = 1, lineheight = 1.05) +
    coord_fixed(xlim = c(0.05, 5.2), ylim = c(-0.1, 5.15), expand = FALSE) +
    labs(title = paste0("O Piódão tem ", n_pt(a$pop), " pessoas\ne ", n_pt(a$cpe_dom), " contratos de luz"),
         subtitle = "Cada ponto é uma pessoa, um contrato, um poste ou um candeeiro\nda freguesia do Piódão, no concelho de Arganil.",
         caption = rodape("E-REDES (nov. e dez. 2026), INE (Censos 2021)", "Contratos ativos em instalações domésticas. Candeeiros: luminárias de iluminação pública.")) +
    tema_noite()
}

## ---- p9-mapa ----
p9_mapa <- function() {
  cortes <- c(0, 0.45, 0.6, 0.8, 1, 1.5, Inf)
  nomes <- c("menos de 45", "45 a 60", "60 a 80", "80 a 100", "100 a 150", "150 ou mais")
  cores <- c("#1f2736", "#2f3857", "#484f80", "#7470ad", "#ff6fbf", "#ffd0ea")
  mapa_cont |> mutate(classe = cut(razao, cortes, nomes, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), na.value = "#4a4a4a", drop = FALSE, name = "Contratos por\n100 habitantes",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = paste0("Em ", n_pt(p9$n), " freguesias há mais\ncontratos de luz do que pessoas"),
         subtitle = paste0("A cor-de-rosa, as freguesias com mais de um contrato doméstico por\nhabitante. São ", pct(p9$area),
                           " do território e ", pct(p9$pop, 1), " da população."),
         caption = rodape("E-REDES (contratos ativos, nov. 2026), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p9-tres ----
# Em quantas destas três contas a freguesia tem mais do que residentes: postes, candeeiros, contratos
p9_tres <- function() {
  nomes <- c("nenhuma", "uma", "duas", "as três")
  cores <- c("#1d2630", "#3b5165", "#7d9db3", ouro)
  mapa_cont |> mutate(classe = factor(nomes[mais + 1], nomes)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), na.value = "#4a4a4a", drop = FALSE, name = "Mais do que\npessoas em",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Onde a rede elétrica\né maior do que a aldeia",
         subtitle = paste0("Três contas: postes, candeeiros e contratos domésticos. A amarelo, as\n", n_pt(p9$tres),
                           " freguesias que têm mais de cada um deles do que residentes."),
         caption = rodape("E-REDES (postes, iluminação pública e contratos, nov. e dez. 2026),\nINE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p9-contadores ----
p9_contadores <- function() {
  quando <- as.Date(c("2022-06-01", "2023-06-01", "2024-06-01", format(p9$emi_fim$data)))
  faltam <- emi_pais$sem[match(quando, emi_pais$data)]
  rotulo <- paste0(c("junho de 2022", "junho de 2023", "junho de 2024", "nov. de 2026"), "\n", n_pt(faltam))
  cortes <- c(-1, 0.01, 0.10, 0.25, 0.40, 0.55, 1)
  nomes <- c("até 1 %", "1 a 10 %", "10 a 25 %", "25 a 40 %", "40 a 55 %", "mais de 55 %")
  cores <- c("#222b38", "#3f3560", "#73438c", "#b1509f", "#ec6fb2", "#ffc3dc")
  d <- emi_mes |> filter(data %in% quando) |>
    mutate(painel = factor(rotulo[match(data, quando)], rotulo), classe = cut(antigo, cortes, nomes))
  mapas <- mapa_conc |> inner_join(d, by = "dtmn", relationship = "one-to-many") |>
    ggplot() + geom_sf(aes(fill = classe), colour = noite, linewidth = 0.08) + facet_wrap(~painel, nrow = 1) +
    scale_fill_manual(values = setNames(cores, nomes), drop = FALSE, name = "Parte dos contratos com contador antigo, por concelho",
                      guide = guide_legend(nrow = 1, title.position = "top", label.position = "bottom", keyheight = unit(8, "pt"), keywidth = unit(50, "pt"))) +
    coord_sf(datum = NA, expand = FALSE) + tema_noite() +
    theme(strip.text = element_text(family = letra_forte, size = 10.5, colour = claro, hjust = 0.5, lineheight = 1.15, margin = margin(b = 6)),
          legend.position = "bottom", legend.key.spacing.x = unit(3, "pt"), legend.margin = margin(t = 6), plot.margin = margin(0, 0, 0, 0))
  linha <- ggplot(emi_pais, aes(data, sem / 1e6)) +
    geom_area(fill = "#3f3560") + geom_line(colour = "#ec6fb2", linewidth = 0.9) +
    geom_point(data = filter(emi_pais, data %in% quando), colour = "#ffc3dc", size = 2.2) +
    annotate("text", x = as.Date("2023-09-15"), y = 1.62, label = "Milhões de contratos sem contador inteligente", family = letra, size = 9.5 / .pt, hjust = 0, colour = claro) +
    scale_x_date(breaks = as.Date(paste0(2023:2026, "-01-01")), date_labels = "%Y", expand = expansion(add = c(20, 20))) +
    scale_y_continuous(breaks = 0:2, limits = c(0, 2.2), expand = expansion(0)) + labs(x = NULL, y = NULL) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank(), plot.margin = margin(12, 4, 0, 0))
  mapas / linha + plot_layout(heights = c(2.35, 1)) +
    plot_annotation(title = "O contador antigo\nestá quase extinto",
                    subtitle = paste0("Em junho de 2022, ", pct(1 - p9$emi_ini$p), " dos contratos não tinham contador\ninteligente. Em novembro de 2026 são ", pct(1 - p9$emi_fim$p, 1), "."),
                    caption = rodape("E-REDES (contratos por tipo de contador), DGT (CAOP 2025)", "Contratos domésticos e não domésticos em baixa tensão normal."), theme = tema_noite())
}

## ---- p9-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  guardar(p9_aldeia(), "post9_1_piodao.png")
  guardar(p9_mapa(), "post9_2_mais_contratos_do_que_pessoas.png")
  guardar(p9_tres(), "post9_3_postes_candeeiros_contratos.png")
  guardar(p9_contadores(), "post9_4_contadores.png")
}
