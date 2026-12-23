# Post 5: a noite de Natal, vista pela rede elétrica.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p5-dados ----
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

## ---- p5-numeros ----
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

## ---- p5-curva ----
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

## ---- p5-anos ----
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

## ---- p5-diferenca ----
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

## ---- p5-dezembro ----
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

## ---- p5-ano-novo ----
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

## ---- p5-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  guardar(p5_curva(), "post5_1_noite_de_natal.png")
  guardar(p5_diferenca(), "post5_2_diferenca.png")
  guardar(p5_anos(), "post5_3_tres_anos.png")
  guardar(p5_dezembro(), "post5_4_dezembro.png")
  guardar(p5_ano_novo(), "relatorio5_ano_novo.png")
}
