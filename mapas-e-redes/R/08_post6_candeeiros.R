# Post 6: candeeiros, LED e lâmpadas de sódio.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p6-dados ----
# Luminárias de iluminação pública do cadastro da E-REDES, em dezembro de 2026. O peso do LED e
# do sódio é sobre as luminárias com tecnologia conhecida. Onde mais de um quarto está por
# definir (Lisboa, Oeiras e outros), não se calcula.
pesos_lum <- function(d) d |>
  mutate(conhecidas = lum_led + lum_sodio + lum_outras, por_definir = lum_nd / lum,
         p_led = if_else(por_definir > 0.25 | conhecidas == 0, NA, lum_led / conhecidas),
         p_sodio = if_else(is.na(p_led), NA, lum_sodio / conhecidas))
freg <- ler_tratado("freguesias.csv") |>
  left_join(ler_tratado("luminarias_freguesia.csv"), by = "dtmnfr") |>
  mutate(across(starts_with(c("lum", "kw_")), \(x) coalesce(x, 0))) |> pesos_lum() |>
  mutate(razao = if_else(outro_distribuidor, NA, lum / pop),
         across(c(p_led, p_sodio), \(x) if_else(outro_distribuidor, NA, x)))
conc <- ler_tratado("concelhos.csv") |> left_join(ler_tratado("luminarias_concelho.csv"), by = "dtmn") |>
  pesos_lum() |> mutate(razao = lum / pop)
mapa_lum <- ler_limites("freguesias") |> left_join(freg, by = "dtmnfr")
mapa_conc <- ler_limites("concelhos")

## ---- p6-numeros ----
servidas <- filter(freg, !outro_distribuidor)
mais <- filter(servidas, lum > pop)
soma <- colSums(select(conc, starts_with(c("lum", "kw_")), conhecidas))
potencia <- tibble(tipo = c("LED", "Sódio", "Outras lâmpadas"), n = soma[c("lum_led", "lum_sodio", "lum_outras")],
                   kw = soma[c("kw_led", "kw_sodio", "kw_outras")]) |> mutate(w = 1000 * kw / n)
p6 <- list(total = soma[["lum"]], hab_por_lum = sum(conc$pop) / soma[["lum"]], p_led = soma[["lum_led"]] / soma[["conhecidas"]],
           p_nd = soma[["lum_nd"]] / soma[["lum"]], por_trocar = soma[["lum_sodio"]] + soma[["lum_outras"]],
           freg_mais = nrow(mais), area_mais = sum(mais$area_km2) / sum(servidas$area_km2), pop_mais = sum(mais$pop) / sum(servidas$pop),
           tambem_postes = sum(mais$postes > mais$pop), rho = cor(servidas$razao, servidas$postes / servidas$pop, method = "spearman"),
           w_led = potencia$w[1], w_sodio = potencia$w[2],
           conc_led = sum(conc$p_led >= 0.99, na.rm = TRUE), conc_nd = filter(conc, is.na(p_led)) |> arrange(desc(por_definir)),
           max_freg = slice_max(servidas, razao, n = 1), max_conc = slice_max(conc, razao, n = 1), min_conc = slice_min(conc, razao, n = 1))
p6$mw_a_menos <- (sum(potencia$kw[2:3]) - p6$por_trocar * p6$w_led / 1000) / 1000

## ---- p6-vizinhos ----
# Que parte das diferenças entre freguesias é diferença entre concelhos, e cinco pares de vizinhos
com_led <- freg |> filter(!is.na(p_led)) |> mutate(dtmn = substr(dtmnfr, 1, 4))
media_led <- weighted.mean(com_led$p_led, com_led$conhecidas)
entre <- com_led |> summarise(m = weighted.mean(p_led, conhecidas), n = sum(conhecidas), .by = dtmn)
p6$entre_concelhos <- sum(entre$n * (entre$m - media_led)^2) / sum(com_led$conhecidas * (com_led$p_led - media_led)^2)
vizinhos <- tibble(a = c("Covilhã", "Póvoa de Varzim", "Almada", "Montijo", "Manteigas"),
                   b = c("Fundão", "Vila do Conde", "Seixal", "Alcochete", "Seia")) |>
  mutate(led_a = conc$p_led[match(a, conc$concelho)], led_b = conc$p_led[match(b, conc$concelho)])

## ---- p6-relevo ----
# Altura e cor: peso das lâmpadas de sódio, por freguesia. Onde já é tudo LED, o mapa é plano e
# branco. Onde falta trocar, sobe e fica laranja.
cortes_luz <- c(0, 0.05, 0.15, 0.30, 0.50, 0.75, 1)
nomes_luz <- c("até 5 %", "5 a 15 %", "15 a 30 %", "30 a 50 %", "50 a 75 %", "mais de 75 %")
cores_luz <- c("#f2f6fb", "#f7e3c4", "#fbc98a", "#fca94f", "#f58518", "#c85a00")
sem_luz <- "#59636e"
fazer_relevo_p6 <- function(ficheiro = "figuras/_relevo_post6.png", ...) {
  v <- terra::vect(mapa_lum)
  molde <- terra::rast(terra::ext(v) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(v, molde)))
  s <- matriz_mapa(terra::rasterize(v, molde, "p_sodio"))
  k <- matrix(c("#dfe6ee", "#f2dcb8", "#fbc27a", "#ffa03c", "#ff7f0e", "#e35f00")[cut(s, cortes_luz, labels = FALSE, include.lowest = TRUE)], nrow(s))
  k[is.na(s)] <- sem_luz
  z <- s; z[is.na(z)] <- 0; z <- z + 0.05; z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 120, theta = -12, phi = 42, zoom = 0.79,
            luz_int = 230, ambiente = "#5a5a5a", ...)
}
p6_relevo <- function(ficheiro = "figuras/_relevo_post6.png") {
  leg <- tibble(nome = nomes_luz, cor = cores_luz, x = 0.035 + 0.158 * (0:5))
  tela_3d(ficheiro, noite, sobe = 0.022) +
    texto(0.035, 0.972, "Onde a noite ainda\né cor de laranja", 22, claro, letra_forte, entre = 1) +
    texto(0.035, 0.862, "Quanto mais alto e mais laranja, mais lâmpadas de sódio\npor trocar na iluminação pública. A branco, quase tudo LED.", 10.5, claro_2, entre = 1.15) +
    annotate("rect", xmin = leg$x, xmax = leg$x + 0.150, ymin = 0.136, ymax = 0.150, fill = leg$cor) +
    texto(leg$x, 0.128, leg$nome, 9, claro_2) +
    texto(0.035, 0.176, "Peso das lâmpadas de sódio, por freguesia", 10, claro, letra_forte) +
    texto(0.035, 0.092, rodape("E-REDES (iluminação pública, dez. 2026), DGT (CAOP 2025)",
      "A cinzento, freguesias sem tecnologia no cadastro ou de outro distribuidor."), 8, claro_2, entre = 1.25)
}

## ---- p6-mapa-sodio ----
p6_mapa_sodio <- function() {
  mapa_lum |> mutate(classe = cut(p_sodio, cortes_luz, nomes_luz, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores_luz, nomes_luz), na.value = sem_luz, drop = FALSE, name = "Lâmpadas\nde sódio",
                      labels = \(x) ifelse(is.na(x), "sem dados", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = "Onde a noite ainda\né cor de laranja",
         subtitle = paste0("Peso das lâmpadas de sódio na iluminação pública, por freguesia.\nNo continente, ", pct(p6$p_led),
                           " das luminárias com tecnologia conhecida são LED."),
         caption = rodape("E-REDES (iluminação pública, dez. 2026), DGT (CAOP 2025)",
                          "Sem dados: tecnologia por definir em mais de um quarto das luminárias, ou outro distribuidor.")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p6-mapa-razao ----
p6_mapa_razao <- function() {
  cortes <- c(0, 0.1, 0.25, 0.5, 1, 2, Inf)
  nomes <- c("menos de 10", "10 a 25", "25 a 50", "50 a 100", "100 a 200", "200 ou mais")
  cores <- c("#1d2a38", "#2c4258", "#45647f", "#6f92ac", "#f2a600", "#ffe08a")
  mapa_lum |> mutate(classe = cut(razao, cortes, nomes, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = NA) +
    geom_sf(data = mapa_conc, fill = NA, colour = noite, linewidth = 0.12) +
    scale_fill_manual(values = setNames(cores, nomes), na.value = "#4a4a4a", drop = FALSE, name = "Candeeiros por\n100 habitantes",
                      labels = \(x) ifelse(is.na(x), "outro distribuidor", x),
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = paste0("Em ", n_pt(p6$freg_mais), " freguesias há mais\ncandeeiros do que pessoas"),
         subtitle = paste0("A amarelo, as freguesias com mais de um candeeiro por habitante.\nSão ", pct(p6$area_mais),
                           " do território e ", pct(p6$pop_mais, 1), " da população."),
         caption = rodape("E-REDES (iluminação pública, dez. 2026), INE (Censos 2021), DGT (CAOP 2025)")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p6-ranking ----
p6_ranking <- function(n = 12) {
  d <- conc |> filter(!is.na(p_led)) |> slice_min(p_led, n = n) |>
    mutate(falta = 1 - p_led, concelho = forcats::fct_reorder(concelho, falta))
  ggplot(d, aes(y = concelho)) +
    geom_col(aes(x = 1), fill = "#e9f0f8", width = 0.62) +
    geom_col(aes(x = falta), fill = "#f58518", width = 0.62) +
    geom_text(aes(x = falta, label = pct(falta)), family = letra_forte, size = 10.5 / .pt, hjust = 1.15, colour = noite) +
    scale_x_continuous(expand = expansion(0), labels = NULL, breaks = NULL) +
    labs(title = "Os concelhos com\nmenos luz LED",
         subtitle = paste0("A laranja, a parte das luminárias que ainda não é LED. A branco, a que já é.\nEm ", n_pt(p6$conc_led),
                           " concelhos, o LED já é 99 % ou mais."),
         x = NULL, y = NULL,
         caption = rodape("E-REDES (iluminação pública, dez. 2026)",
                          paste0("Só luminárias com tecnologia conhecida. Ficam de fora ", enumerar(p6$conc_nd$concelho), ",\nonde mais de um quarto está por definir no cadastro."))) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(size = 11, colour = claro, hjust = 1, margin = margin(r = 6)))
}

## ---- p6-potencia ----
p6_potencia <- function() {
  d <- potencia |> filter(tipo != "Outras lâmpadas") |> mutate(tipo = factor(tipo, c("Sódio", "LED")))
  ggplot(d, aes(w, forcats::fct_rev(tipo))) +
    geom_col(aes(fill = tipo), width = 0.5) +
    geom_text(aes(label = paste0(n_pt(w), " W")), family = letra_forte, size = 24 / .pt, hjust = -0.12, colour = claro) +
    geom_text(aes(x = 0, label = paste0(tipo, ": ", n_pt(n), " luminárias")), family = letra, size = 11 / .pt, hjust = 0, nudge_y = 0.34, colour = claro_2) +
    annotate("text", x = 0, y = 0.42, hjust = 0, vjust = 1, family = letra, size = 11.5 / .pt, colour = claro_2, lineheight = 1.15,
             label = paste0("Ainda há ", n_pt(p6$por_trocar), " luminárias que não são LED. Com a potência\nmédia das LED, a potência instalada desceria ", n_pt(p6$mw_a_menos), " MW.")) +
    scale_fill_manual(values = c("Sódio" = "#f58518", LED = "#e9f0f8"), guide = "none") +
    scale_x_continuous(limits = c(0, 145), expand = expansion(0), labels = NULL) +
    scale_y_discrete(labels = NULL, expand = expansion(add = c(0.95, 0.5))) +
    labs(title = paste0("Um candeeiro de sódio\ntem a potência de ", n_pt(p6$w_sodio / p6$w_led, 1), " de LED"),
         subtitle = "Potência média de cada luminária da iluminação pública, em watts.",
         x = NULL, y = NULL,
         caption = rodape("E-REDES (iluminação pública, dez. 2026)", "Potência instalada a dividir pelo número de luminárias de cada tecnologia.")) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank())
}

## ---- p6-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post6.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p6()
  guardar(p6_relevo(), "post6_1_relevo.jpg")
  guardar(p6_mapa_razao(), "post6_2_mais_candeeiros_do_que_pessoas.png")
  guardar(p6_ranking(), "post6_3_menos_led.png")
  guardar(p6_potencia(), "post6_4_potencia.png")
  guardar(p6_mapa_sodio(), "relatorio6_mapa_sodio.png")
}
