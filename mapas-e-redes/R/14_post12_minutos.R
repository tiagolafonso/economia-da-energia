# Post 12: minutos sem luz.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p12-dados ----
# SAIDI em baixa tensão: minutos por ano sem luz, em média, por cliente, em interrupções com mais de
# 3 minutos, previstas ou acidentais. Os eventos que a ERSE classifica como excecionais não entram. A
# medida de cada concelho é a mediana de 12 anos, porque um só temporal muda a ordem de um ano.
cont <- ler_tratado("continuidade_concelho_ano.csv") |>
  left_join(ler_tratado("concelhos.csv") |> select(dtmn, concelho, distrito, area_km2, pop), by = "dtmn")
minutos <- cont |> summarise(mediana = median(saidi_bt), media = mean(saidi_bt), q1 = quantile(saidi_bt, 0.25), q3 = quantile(saidi_bt, 0.75),
                             minimo = min(saidi_bt), maximo = max(saidi_bt), vezes = median(saifi_bt), .by = c(dtmn, concelho, pop, area_km2, contratos_bt))
mapa_min <- ler_limites("concelhos") |> left_join(minutos, by = "dtmn")
pais <- cont |> summarise(minutos = weighted.mean(saidi_bt, contratos_bt), .by = ano) |> arrange(ano)
# ERSE, Relatório da Qualidade de Serviço Técnica do Setor Elétrico 2025: SAIDI BT, em minutos por cliente
erse <- c(total = 751.93, sem_excecionais = 87.83, apagao = 601.36)

## ---- p12-numeros ----
em_horas <- function(m) { m <- round(m); if_else(m < 60, paste0(m, " min"), paste0(m %/% 60, " h ", sprintf("%02d", m %% 60), " min")) }
de <- function(nome, coluna = "mediana") minutos[[coluna]][match(nome, minutos$concelho)]
p12 <- list(mediana = median(minutos$mediana), menos = slice_min(minutos, mediana, n = 10), mais = slice_max(minutos, mediana, n = 10),
            ate60 = sum(minutos$mediana < 60), cl_ate60 = sum(minutos$contratos_bt[minutos$mediana < 60]) / sum(minutos$contratos_bt),
            mais120 = sum(minutos$mediana > 120), cl_mais120 = sum(minutos$contratos_bt[minutos$mediana > 120]) / sum(minutos$contratos_bt),
            pior = cont |> slice_max(saidi_bt, n = 1, by = ano) |> arrange(ano), rho_dens = cor(minutos$mediana, minutos$pop / minutos$area_km2, method = "spearman"),
            anos_guarda = cont |> filter(concelho %in% c("Guarda", "Lisboa")) |> select(ano, concelho, saidi_bt) |> pivot_wider(names_from = concelho, values_from = saidi_bt))
largo <- cont |> select(dtmn, ano, saidi_bt) |> pivot_wider(names_from = ano, values_from = saidi_bt) |> select(-dtmn) |> as.matrix()
ultimos <- filter(pais, ano >= 2018)
p12$soma8 <- sum(ultimos$minutos)
p12$entre_anos <- median(cor(largo, method = "spearman")[lower.tri(diag(ncol(largo)))])
p12$metades <- cor(apply(largo[, 1:6], 1, median), apply(largo[, 7:12], 1, median), method = "spearman")

## ---- p12-mapa ----
# Como as luzes vistas de cima: claro onde falha pouco, escuro onde falha muito
p12_mapa <- function() {
  cortes <- c(0, 45, 60, 90, 120, 180, Inf)
  nomes <- c("menos de 45 min", "45 min a 1 h", "1 h a 1 h 30", "1 h 30 a 2 h", "2 a 3 h", "mais de 3 h")
  cores <- c("#fff0bd", "#ffcf5c", "#c18a2c", "#7a5526", "#453425", "#211d1f")
  mapa_min |> mutate(classe = cut(mediana, cortes, nomes, right = FALSE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = noite, linewidth = 0.15) +
    geom_sf(data = ler_limites("continente"), fill = NA, colour = "#6d6250", linewidth = 0.2) +
    scale_fill_manual(values = setNames(cores, nomes), drop = FALSE, name = "Sem luz, por ano",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"), override.aes = list(colour = "#6d6250", linewidth = 0.2))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Quanto mais escuro,\nmais tempo sem luz",
         subtitle = "Tempo que um cliente de baixa tensão fica sem eletricidade num ano, em\nmédia no concelho. Mediana de 2014 a 2025.",
         caption = rodape("E-REDES (continuidade de serviço), DGT (CAOP 2025)", "Interrupções com mais de 3 minutos. Não conta o apagão nem outros eventos excecionais.")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p12-ranking ----
p12_ranking <- function() {
  d <- bind_rows(slice_min(minutos, mediana, n = 10) |> arrange(mediana), slice_max(minutos, mediana, n = 8) |> arrange(mediana)) |>
    mutate(lado = rep(c("Os dez com menos", "Os oito com mais"), c(10, 8)), concelho = factor(concelho, rev(concelho)))
  ggplot(d, aes(mediana, concelho)) +
    geom_segment(aes(x = q1, xend = q3, yend = concelho), colour = "#6b4d17", linewidth = 3.4, lineend = "round") +
    geom_point(aes(colour = concelho %in% c("Guarda", "Lisboa")), size = 3.6) +
    geom_text(aes(x = pmax(q3, mediana), label = em_horas(mediana)), family = letra_forte, size = 10.5 / .pt, hjust = 0, nudge_x = 9, colour = claro) +
    facet_grid(lado ~ ., scales = "free_y", space = "free_y") +
    scale_colour_manual(values = c("FALSE" = "#ffb52e", "TRUE" = "#fff0bd"), guide = "none") +
    scale_x_continuous(breaks = 60 * (0:5), labels = \(x) paste0(x / 60, " h"), limits = c(0, 440), expand = expansion(c(0.01, 0))) +
    labs(title = "A Guarda fica menos tempo\nsem luz do que Lisboa",
         subtitle = "Tempo sem luz por ano, por cliente de baixa tensão. Ponto: mediana de\n2014 a 2025. Barra: metade central dos 12 anos.",
         x = NULL, y = NULL, caption = rodape("E-REDES (continuidade de serviço)", "Interrupções com mais de 3 minutos. Não conta o apagão nem outros eventos excecionais.")) +
    tema_noite_grafico() + theme(panel.grid.major.y = element_blank(), strip.text.y = element_text(size = 10, colour = claro_2, angle = -90, hjust = 0.5, margin = margin(l = 6)),
                                 axis.text.y = element_text(size = 10.5, colour = claro, hjust = 1, margin = margin(r = 6)), panel.spacing = unit(14, "pt"))
}

## ---- p12-anos ----
p12_anos <- function() {
  set.seed(12)
  d <- cont |> mutate(x = ano + runif(n(), -0.28, 0.28)) |> anti_join(p12$pior, by = c("ano", "dtmn"))
  ggplot(d) + geom_point(aes(x, saidi_bt), colour = "#c18a2c", alpha = 0.55, size = 0.7, shape = 16) +
    geom_line(data = pais, aes(ano, minutos), colour = claro, linewidth = 0.8) +
    geom_point(data = p12$pior, aes(ano, saidi_bt), colour = ouro, size = 2.4) +
    geom_text(data = p12$pior, aes(ano, saidi_bt, label = paste0(concelho, "\n", n_pt(saidi_bt)), hjust = case_when(ano == 2017 ~ 0.85, ano == 2018 ~ 0.15, ano == 2025 ~ 0.72, TRUE ~ 0.5)), family = letra_forte, size = 8.6 / .pt, colour = claro, vjust = -0.35, lineheight = 1) +
    scale_x_continuous(breaks = 2014:2025, labels = \(x) ifelse(x %in% c(2014, 2025), x, paste0("'", substr(x, 3, 4))), expand = expansion(add = c(0.75, 0.75))) +
    scale_y_continuous(breaks = 60 * c(0, 2, 4, 6, 8, 10, 12, 14), labels = \(x) paste0(x / 60, " h"), limits = c(0, 930), expand = expansion(0)) +
    labs(title = "Cada ano tem o seu\nconcelho às escuras",
         subtitle = "Tempo sem luz por cliente. Cada ponto é um concelho, e o pior de cada\nano tem o nome e os minutos. A linha é a média do continente.",
         x = NULL, y = NULL, caption = rodape("E-REDES (continuidade de serviço)", "Interrupções com mais de 3 minutos. Não conta o apagão nem outros eventos excecionais.")) +
    tema_noite_grafico() + theme(panel.grid.major.x = element_blank())
}

## ---- p12-apagao ----
p12_apagao <- function() {
  d <- bind_rows(ultimos |> transmute(linha = 2, nome = as.character(ano), v = minutos), tibble(linha = 1, nome = "28 de abril de 2025", v = erse[["apagao"]])) |>
    mutate(topo = cumsum(v), base = topo - v, .by = linha)
  ggplot(d) + geom_rect(aes(xmin = base, xmax = topo, ymin = linha - 0.27, ymax = linha + 0.27, fill = linha == 1), colour = noite, linewidth = 1) +
    geom_text(data = filter(d, linha == 2), aes((base + topo) / 2, 2, label = paste0(nome, "\n", n_pt(v))), family = letra_forte, size = 9.5 / .pt, colour = noite, lineheight = 1.05) +
    geom_text(data = filter(d, linha == 1), aes(topo / 2, 1, label = paste0(nome, ": ", n_pt(v), " minutos")), family = letra_forte, size = 13 / .pt, colour = noite) +
    annotate("text", x = 0, y = c(2.36, 1.36), label = c(paste0("Oito anos de falhas normais: ", n_pt(p12$soma8), " minutos"), "Um só dia, o do apagão"), family = letra, size = 11.5 / .pt, hjust = 0, vjust = 0, colour = claro) +
    scale_fill_manual(values = c("FALSE" = "#c18a2c", "TRUE" = "#fff0bd"), guide = "none") +
    scale_x_continuous(expand = expansion(0)) + scale_y_continuous(limits = c(0.45, 2.7), expand = expansion(0)) +
    labs(title = "O apagão valeu\noito anos de falhas",
         subtitle = "Minutos sem luz por cliente de baixa tensão, em Portugal continental.",
         caption = rodape("E-REDES (continuidade de serviço), ERSE (Relatório da Qualidade de Serviço\nTécnica 2025)", "Os anos não contam eventos excecionais, como o apagão e os maiores temporais.")) + tema_noite()
}

## ---- p12-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  guardar(p12_mapa(), "post12_1_mapa.png")
  guardar(p12_ranking(), "post12_2_guarda_e_lisboa.png")
  guardar(p12_anos(), "post12_3_cada_ano.png")
  guardar(p12_apagao(), "post12_4_apagao.png")
}
