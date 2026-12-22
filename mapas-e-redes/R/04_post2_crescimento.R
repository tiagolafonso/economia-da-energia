# 04_post2_crescimento.R
# Post 2: onde o autoconsumo mais cresceu, de janeiro de 2023 a novembro de 2026.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p2-dados ----
# Compara-se por concelho. Entre maio e setembro de 2026 a E-REDES passou as freguesias para a
# divisão de 2025, por isso os códigos de freguesia não são comparáveis ao longo da série.
conc <- ler_tratado("concelhos.csv")
upac_conc <- ler_tratado("upac_concelho_mes.csv")
upac_cont <- ler_tratado("upac_continente_mes.csv")
mes_ini <- min(upac_conc$data); mes_fim <- max(upac_conc$data)

cresc <- upac_conc |> filter(data %in% c(mes_ini, mes_fim)) |>
  mutate(t = if_else(data == mes_ini, "ini", "fim")) |> select(-data) |>
  pivot_wider(names_from = t, values_from = c(n, kw)) |>
  inner_join(conc, by = "dtmn") |>
  mutate(taxa_ini = 1000 * n_ini / pop, taxa_fim = 1000 * n_fim / pop,
         aumento = taxa_fim - taxa_ini, vezes = n_fim / n_ini)
mapa_cresc <- ler_limites("concelhos") |> left_join(cresc, by = "dtmn")
contorno <- ler_limites("continente")

## ---- p2-numeros ----
dias <- as.numeric((seq(mes_fim, by = "month", length.out = 2)[2] - 1) - (seq(mes_ini, by = "month", length.out = 2)[2] - 1))
p2 <- list(n_ini = sum(cresc$n_ini), n_fim = sum(cresc$n_fim), mw_ini = sum(cresc$kw_ini) / 1000,
           mw_fim = sum(cresc$kw_fim) / 1000, dias = dias)
p2$por_dia <- (p2$n_fim - p2$n_ini) / dias
p2$minutos <- 24 * 60 / p2$por_dia
p2$max <- slice_max(cresc, aumento, n = 1); p2$min <- slice_min(cresc, aumento, n = 1)
modelo_conv <- lm(log(vezes) ~ log(taxa_ini), data = cresc)
p2$beta <- unname(coef(modelo_conv)[2])
p2$dp_ini <- sd(log(cresc$taxa_ini)); p2$dp_fim <- sd(log(cresc$taxa_fim))

## ---- p2-relevo ----
cortes_c <- c(0, 5, 10, 20, 35, 50, Inf)
nomes_c <- c("menos de 5", "5 a 10", "10 a 20", "20 a 35", "35 a 50", "50 ou mais")
cores_c <- rampa$autoconsumo[c(1, 2, 3, 4, 5, 7)]
fazer_relevo_p2 <- function(ficheiro = "figuras/_relevo_post2.png", ...) {
  v <- terra::vect(mapa_cresc)
  molde <- terra::rast(terra::ext(v) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  a <- matriz_mapa(terra::rasterize(v, molde, "taxa_ini"))
  b <- matriz_mapa(terra::rasterize(v, molde, "taxa_fim"))
  pinta <- \(m) matrix(cores_c[cut(m, cortes_c, labels = FALSE, right = FALSE)], nrow(m))
  meio <- matrix(NA, 36, sum(colSums(dentro) > 0))
  z <- rbind(aparar(a, dentro), meio, aparar(b, dentro)) + 1.5
  k <- rbind(aparar(pinta(a), dentro), meio, aparar(pinta(b), dentro)); k[is.na(z)] <- NA
  relevo_3d(z, k, ficheiro, exagero = 210, phi = 47, zoom = 0.74, ...)
}
p2_relevo <- function(ficheiro = "figuras/_relevo_post2.png") {
  legenda <- tibble(nome = nomes_c, cor = cores_c, x = 0.035 + 0.158 * (0:5))
  tela_3d(ficheiro, sobe = 0.045) +
    texto(0.035, 0.972, "O autoconsumo mais do que\nduplicou em menos de quatro anos", 20, familia = letra_forte, entre = 1) +
    texto(0.035, 0.872, "Janeiro de 2023", 12.5, tinta, letra_forte) +
    texto(0.035, 0.847, paste0(n_pt(p2$n_ini), " instalações, ", n_pt(p2$mw_ini), " MW"), 9.5, tinta_2) +
    texto(0.530, 0.872, "Novembro de 2026", 12.5, tinta, letra_forte) +
    texto(0.530, 0.847, paste0(n_pt(p2$n_fim), " instalações, ", n_pt(p2$mw_fim), " MW"), 9.5, tinta_2) +
    texto(0.035, 0.196, "Instalações por mil habitantes, por concelho", 10, tinta, letra_forte) +
    annotate("rect", xmin = legenda$x, xmax = legenda$x + 0.150, ymin = 0.152, ymax = 0.168, fill = legenda$cor) +
    texto(legenda$x, 0.143, legenda$nome, 9, tinta_2) +
    texto(0.035, 0.098, rodape("E-REDES (autoconsumo), INE (Censos 2021), DGT (CAOP 2025)",
      "Os dois mapas têm a mesma escala de alturas e de cores."), 8, tinta_2, entre = 1.25)
}

## ---- p2-mapa ----
p2_mapa <- function() {
  cortes_a <- c(0, 5, 10, 20, 25, 30, Inf)
  nomes_a <- c("menos de 5", "5 a 10", "10 a 20", "20 a 25", "25 a 30", "30 ou mais")
  etiquetas <- tibble::tribble(
    ~concelho,             ~lx,     ~ly,     ~fim_x,
    "Óbidos",              -268000,  -20000, -196000,
    "Amadora",             -268000,  -92000, -196000,
    "Ferreira do Zêzere",   196000,  -52000,  192000,
    "Santa Comba Dão",      196000,   40000,  192000)
  destaque <- inner_join(mapa_cresc, etiquetas, by = "concelho") |>
    mutate(rotulo = paste0("+", if_else(aumento < 10, n_pt(aumento, 1), n_pt(aumento)), " por mil"))
  destaque <- bind_cols(st_drop_geometry(destaque),
                        as_tibble(st_coordinates(suppressWarnings(st_point_on_surface(destaque)))))
  mapa_cresc |> mutate(classe = cut(aumento, cortes_a, nomes_a, right = FALSE)) |>
    ggplot() +
    geom_sf(aes(fill = classe), colour = "white", linewidth = 0.18) +
    geom_sf(data = contorno, fill = NA, colour = "#a89a92", linewidth = 0.22) +
    geom_segment(data = destaque, aes(X, Y, xend = fim_x, yend = ly - 9000), colour = tinta, linewidth = 0.3) +
    geom_point(data = destaque, aes(X, Y), shape = 21, fill = "white", colour = tinta, size = 1.6, stroke = 0.5) +
    geom_text(data = destaque, aes(lx, ly, label = concelho), family = letra_forte, size = 10 / .pt, hjust = 0, vjust = 1, colour = tinta) +
    geom_text(data = destaque, aes(lx, ly - 21000, label = rotulo), family = letra, size = 9.5 / .pt, hjust = 0, vjust = 1, colour = tinta_2) +
    scale_fill_manual(values = setNames(cores_c, nomes_a), drop = FALSE, name = "Aumento por\nmil habitantes",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA, clip = "off") +
    labs(title = "Por habitante, foi em Óbidos que\no autoconsumo mais cresceu",
         subtitle = paste0("Aumento das instalações por mil habitantes, de janeiro de 2023\na novembro de 2026. Em Óbidos passaram de ",
                           n_pt(p2$max$n_ini), " para ", n_pt(p2$max$n_fim), "."),
         caption = rodape("E-REDES (autoconsumo), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_base() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p2-escaloes ----
escaloes <- c("]0, 4]" = "até 4 kW", "]4, 20.7]" = "4 a 20,7 kW", "]20.7, 30]" = "20,7 a 30 kW",
              "]30, 1000]" = "30 a 1000 kW", ">1000" = "mais de 1000 kW")
contributo <- upac_cont |> filter(data %in% c(mes_ini, mes_fim)) |>
  mutate(t = if_else(data == mes_ini, "ini", "fim")) |> select(-data) |>
  pivot_wider(names_from = t, values_from = c(n, kw), values_fill = 0) |>
  transmute(escalao = factor(unname(escaloes[escalao]), escaloes), dn = n_fim - n_ini, dmw = (kw_fim - kw_ini) / 1000) |>
  arrange(escalao) |>
  mutate(grupo = factor(case_when(escalao == "até 4 kW" ~ "até 4 kW", escalao %in% c("4 a 20,7 kW", "20,7 a 30 kW") ~ "4 a 30 kW",
                                  TRUE ~ "mais de 30 kW"), c("até 4 kW", "4 a 30 kW", "mais de 30 kW")))
partes <- contributo |> summarise(dn = sum(dn), dmw = sum(dmw), .by = grupo) |>
  pivot_longer(c(dn, dmw), names_to = "medida", values_to = "v") |>
  mutate(parte = v / sum(v), .by = medida)

p2_escaloes <- function() {
  tot <- summarise(partes, v = sum(v), .by = medida)
  titulo <- c(dn = paste0("+", n_pt(tot$v[tot$medida == "dn"]), " instalações"),
              dmw = paste0("+", n_pt(tot$v[tot$medida == "dmw"]), " MW de potência"))
  d <- partes |> mutate(medida = factor(titulo[medida], titulo), grupo = forcats::fct_rev(grupo))
  ggplot(d, aes(parte, grupo)) +
    geom_col(aes(fill = grupo), width = 0.62) +
    geom_text(aes(label = pct(parte), x = parte), family = letra_forte, size = 12 / .pt, hjust = -0.18, colour = tinta) +
    facet_wrap(~medida, ncol = 1) +
    scale_fill_manual(values = c("até 4 kW" = rampa$autoconsumo[3], "4 a 30 kW" = rampa$autoconsumo[4], "mais de 30 kW" = rampa$autoconsumo[6]), guide = "none") +
    scale_x_continuous(limits = c(0, 1), expand = expansion(c(0, 0.04)), labels = NULL) +
    labs(title = "As pequenas fazem o número.\nAs grandes fazem a potência.",
         subtitle = "Peso de cada escalão de potência no crescimento do autoconsumo\nentre janeiro de 2023 e novembro de 2026.",
         x = NULL, y = NULL, caption = rodape("E-REDES (autoconsumo)", "Escalões pela potência instalada de cada unidade.")) +
    tema_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(hjust = 1, size = 10.5, colour = tinta, margin = margin(r = 6)),
                           strip.text = element_text(size = 13), panel.spacing.y = unit(26, "pt"))
}

## ---- p2-convergencia ----
p2_convergencia <- function() {
  nomes <- c("Óbidos", "Amadora", "Lisboa", "Porto", "Alcoutim", "Covilhã", "Vila Velha de Ródão", "Alfândega da Fé", "Odivelas", "Sousel", "Montijo")
  grelha_x <- tibble(taxa_ini = exp(seq(log(min(cresc$taxa_ini)), log(max(cresc$taxa_ini)), length.out = 100)))
  prev <- predict(modelo_conv, grelha_x, interval = "confidence") |> exp() |> as_tibble() |> bind_cols(grelha_x)
  ggplot(cresc, aes(taxa_ini, vezes)) +
    geom_ribbon(data = prev, aes(y = fit, ymin = lwr, ymax = upr), fill = "#d5d5d5", alpha = 0.7) +
    geom_line(data = prev, aes(y = fit), colour = tinta_2, linewidth = 0.6) +
    geom_point(aes(size = pop), shape = 21, fill = cor[["autoconsumo"]], colour = "white", stroke = 0.35, alpha = 0.85) +
    ggrepel::geom_text_repel(data = filter(cresc, concelho %in% nomes), aes(label = concelho), family = letra, size = 9.5 / .pt,
                             colour = tinta, bg.color = "white", bg.r = 0.18, min.segment.length = 0.1, segment.size = 0.25,
                             box.padding = 0.45, seed = 7, max.overlaps = Inf) +
    scale_x_log10(breaks = c(1.5, 3, 5, 10, 20, 35), labels = \(x) n_pt(x, ifelse(x == 1.5, 1, 0))) +
    scale_y_continuous(breaks = 2:5, labels = \(x) paste0("× ", x), limits = c(1.6, 4.85)) +
    scale_size_area(max_size = 9, guide = "none") +
    labs(title = "Quem partiu atrás cresceu mais\ndepressa, mas a distância mantém-se",
         subtitle = "Cada ponto é um concelho; o tamanho é a população. A linha é a\nregressão entre concelhos, com intervalo de confiança a 95 %.",
         x = "Instalações por mil habitantes em janeiro de 2023 (escala logarítmica)",
         y = "Multiplicação até novembro de 2026",
         caption = rodape("E-REDES (autoconsumo), INE (Censos 2021)")) +
    tema_grafico()
}

## ---- p2-mensal ----
mensal <- upac_cont |> summarise(n = sum(n), .by = data) |> arrange(data) |> mutate(novas = n - lag(n)) |> filter(!is.na(novas))
p2_mensal <- function() {
  media <- mean(mensal$novas)
  ggplot(mensal, aes(data, novas)) +
    geom_col(fill = cor[["autoconsumo"]], width = 22) +
    geom_hline(yintercept = media, colour = tinta_2, linewidth = 0.5, linetype = "42") +
    annotate("text", x = max(mensal$data) + 15, y = media, label = paste0("média ", n_pt(media)), family = letra_forte,
             size = 10 / .pt, hjust = 1, vjust = -0.7, colour = tinta) +
    scale_x_date(breaks = as.Date(paste0(2024:2026, "-01-01")), labels = \(x) format(x, "%Y"), expand = expansion(add = 20)) +
    scale_y_continuous(labels = \(x) n_pt(x), expand = expansion(c(0, 0.05))) +
    labs(title = paste0("Em média, mais uma instalação\na cada ", n_pt(p2$minutos), " minutos"),
         subtitle = "Aumento líquido mensal do número de unidades de autoconsumo.",
         x = NULL, y = NULL, caption = rodape("E-REDES (autoconsumo)", "Diferença entre o total de cada mês e o do mês anterior.")) +
    tema_grafico() + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(margin = margin(t = 5)))
}

## ---- p2-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post2.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p2()
  guardar(p2_relevo(), "post2_1_relevo.jpg")
  guardar(p2_mapa(), "post2_2_mapa.png")
  guardar(p2_escaloes(), "post2_3_escaloes.png")
  guardar(p2_convergencia(), "post2_4_convergencia.png")
  guardar(p2_mensal(), "relatorio2_mensal.png")
}
