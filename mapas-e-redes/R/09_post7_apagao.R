# Post 7: o apagão de 28 de abril de 2025, de 15 em 15 minutos.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p7-dados ----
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

## ---- p7-numeros ----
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

## ---- p7-linhas ----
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

## ---- p7-dia ----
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

## ---- p7-regresso ----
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

## ---- p7-relevo ----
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

## ---- p7-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post7.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p7()
  guardar(p7_relevo(), "post7_1_relevo.jpg")
  guardar(p7_dia(), "post7_2_o_dia.png")
  guardar(p7_linhas(), "post7_3_cada_linha_um_dia.png")
  guardar(p7_regresso(), "post7_4_regresso.png")
}
