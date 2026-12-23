# Post 11: concelhos que injetam na rede mais eletricidade renovável do que consomem.
if (!exists("tema_base")) source("R/00_config.R", encoding = "UTF-8")

## ---- p11-dados ----
# Energia renovável injetada na rede de distribuição (E-REDES) e na de transporte (REN) e consumo em
# todos os níveis de tensão, por concelho. A injeção inclui a das centrais com bombagem.
conc <- ler_tratado("concelhos.csv") |> select(dtmn, concelho, distrito, area_km2, pop)
energia <- ler_tratado("energia_concelho_mes.csv") |> mutate(injetada = injetada_distribuicao + injetada_transporte)
por_ano <- energia |> summarise(across(c(injetada, injetada_distribuicao, consumo), sum), .by = c(ano, dtmn)) |>
  left_join(conc, by = "dtmn") |> mutate(razao = injetada / consumo)
e25 <- filter(por_ano, ano == 2025)
mapa_e25 <- ler_limites("concelhos") |> left_join(e25, by = "dtmn")
# Concelhos com grandes centrais reversíveis (lista das áreas de balanço da ERSE e anuário da APREN)
com_bombagem <- c("Ribeira de Pena", "Vieira do Minho", "Montalegre", "Terras de Bouro", "Carrazeda de Ansiães",
                  "Torre de Moncorvo", "Marco de Canaveses", "Penacova", "Moura")

## ---- p11-numeros ----
mais25 <- filter(e25, injetada > consumo)
trio <- filter(e25, concelho %in% c("Miranda do Douro", "Mogadouro", "Cinfães")) |> arrange(desc(injetada))
duo <- filter(e25, concelho %in% c("Lisboa", "Porto")) |> arrange(desc(consumo))
gwh <- function(x, casas = 0) n_pt(x / 1e6, casas)
p11 <- list(n = nrow(mais25), area = sum(mais25$area_km2) / sum(e25$area_km2), pop = sum(mais25$pop) / sum(e25$pop),
            injetada = sum(e25$injetada) / 1e9, consumo = sum(e25$consumo) / 1e9, trio = sum(trio$injetada), duo = sum(duo$consumo),
            pop_trio = sum(trio$pop), pop_duo = sum(duo$pop), topo = slice_max(e25, razao, n = 12) |> mutate(dias = 365 / razao),
            fundo = slice_min(e25, razao, n = 5), dez_mais = slice_max(e25, injetada, n = 10))
p11$parte_dez <- sum(p11$dez_mais$injetada) / sum(e25$injetada)

## ---- p11-relevo ----
cortes_r <- c(0, 0.1, 0.5, 1, 3, 10, Inf)
nomes_r <- c("menos de 10 %", "10 a 50 %", "50 a 100 %", "1 a 3 vezes", "3 a 10 vezes", "mais de 10 vezes")
cores_r <- c("#26323f", "#3f566b", "#6d8ba3", "#c9861a", "#ffb52e", "#ffe7a3")
# Altura: energia injetada em 2025. Cor: quanto isso é do consumo do concelho, em tons mais vivos do
# que os da legenda, para compensar a luz da imagem em 3D.
fazer_relevo_p11 <- function(ficheiro = "figuras/_relevo_post11.png", ...) {
  tv <- terra::vect(mapa_e25)
  molde <- terra::rast(terra::ext(tv) + 1000, resolution = 500, crs = "EPSG:3763")
  dentro <- !is.na(matriz_mapa(terra::rasterize(tv, molde)))
  z <- matriz_mapa(terra::rasterize(tv, molde, "injetada")) / 1e6
  k <- matrix(c("#1d2a36", "#33495e", "#587791", "#d47c00", "#ffa200", "#ffd84d")[cut(matriz_mapa(terra::rasterize(tv, molde, "razao")), cortes_r, labels = FALSE, include.lowest = TRUE)], nrow(z))
  z <- z + 12; z[!dentro] <- NA; k[!dentro] <- NA
  relevo_3d(aparar(z, dentro), aparar(k, dentro), ficheiro, exagero = 330, theta = -14, phi = 38, zoom = 0.90,
            luz_int = 250, ambiente = "#5a5a5a", ...)
}
p11_relevo <- function(ficheiro = "figuras/_relevo_post11.png") {
  leg <- tibble(nome = nomes_r, cor = cores_r, x = 0.035 + 0.158 * (0:5))
  nota <- function(nome) paste0(nome, "\n", gwh(e25$injetada[e25$concelho == nome]), " GWh")
  tela_3d(ficheiro, noite, sobe = 0.0) +
    texto(c(0.342, 0.300, 0.285), c(0.775, 0.553, 0.372), c(nota("Vieira do Minho"), nota("Figueira da Foz"), nota("Lisboa")), 9, claro, letra_forte, h = 1) +
    texto(c(0.648, 0.452), c(0.767, 0.728), c(nota("Miranda do Douro"), sub(" de ", "\nde ", nota("Ribeira de Pena"))), 9, claro, letra_forte) +
    texto(0.035, 0.972, "A eletricidade renovável\nnasce longe das cidades", 22, claro, letra_forte, entre = 1) +
    texto(0.035, 0.862, "Cada torre é a energia renovável que um concelho injetou na rede em 2025.\nA amarelo, os que injetaram mais do que consumiram.", 10.5, claro_2, entre = 1.15) +
    texto(0.035, 0.158, "Energia injetada, face ao consumo do concelho", 10, claro, letra_forte) +
    annotate("rect", xmin = leg$x, xmax = leg$x + 0.150, ymin = 0.118, ymax = 0.132, fill = leg$cor) +
    texto(leg$x, 0.110, leg$nome, 8.5, claro_2) +
    texto(0.035, 0.074, rodape("E-REDES (energia injetada e consumos, com dados da REN), DGT (CAOP 2025)", "Inclui a energia das centrais com bombagem."), 8, claro_2, entre = 1.25)
}

## ---- p11-comparar ----
p11_comparar <- function() {
  d <- bind_rows(trio |> transmute(coluna = 1, concelho, v = injetada / 1e6), duo |> transmute(coluna = 2, concelho, v = consumo / 1e6)) |>
    mutate(topo = cumsum(v), base = topo - v, .by = coluna)
  tons <- c("Miranda do Douro" = "#ffb52e", "Cinfães" = "#e89a1f", "Mogadouro" = "#c9861a", Lisboa = "#6fb1e8", Porto = "#4b86b8")
  cab <- tibble(coluna = 1:2, y = c(p11$trio, p11$duo) / 1e6, total = paste0(gwh(c(p11$trio, p11$duo)), " GWh"),
                nota = c(paste0("injetados na rede por três\nconcelhos com ", n_pt(p11$pop_trio), " habitantes"), paste0("consumidos em Lisboa e no\nPorto, com ", n_pt(p11$pop_duo), " habitantes")))
  ggplot(d) + geom_rect(aes(xmin = coluna - 0.36, xmax = coluna + 0.36, ymin = base, ymax = topo, fill = concelho), colour = noite, linewidth = 1) +
    geom_text(aes(coluna, (base + topo) / 2, label = paste0(concelho, "\n", n_pt(v))), family = letra_forte, size = 12.5 / .pt, colour = noite, lineheight = 1.05) +
    geom_text(data = cab, aes(coluna, y + 1010, label = total), family = letra_forte, size = 19 / .pt, colour = claro, vjust = 1) +
    geom_text(data = cab, aes(coluna, y + 640, label = nota), family = letra, size = 10.5 / .pt, colour = claro_2, vjust = 1, lineheight = 1.1) +
    scale_fill_manual(values = tons, guide = "none") + scale_x_continuous(limits = c(0.55, 2.45), expand = expansion(0)) +
    scale_y_continuous(limits = c(0, 6100), expand = expansion(0)) +
    labs(title = "Três concelhos injetam mais\ndo que Lisboa e Porto gastam",
         subtitle = "Eletricidade renovável injetada na rede e eletricidade consumida em 2025.",
         caption = rodape("E-REDES (energia injetada e consumos, com dados da REN), INE (Censos 2021)", "As grandes barragens destes três concelhos não têm bombagem.")) + tema_noite()
}

## ---- p11-mapa ----
p11_mapa <- function() {
  mapa_e25 |> mutate(classe = cut(razao, cortes_r, nomes_r, include.lowest = TRUE)) |>
    ggplot() + geom_sf(aes(fill = classe), colour = noite, linewidth = 0.15) +
    scale_fill_manual(values = setNames(cores_r, nomes_r), drop = FALSE, name = "Energia injetada\nface ao consumo",
                      guide = guide_legend(keyheight = unit(12, "pt"), keywidth = unit(14, "pt"))) +
    coord_sf(xlim = c(-268000, 312000), ylim = c(-301000, 277000), expand = FALSE, datum = NA) +
    labs(title = paste0(n_pt(p11$n), " concelhos injetam mais\neletricidade do que consomem"),
         subtitle = paste0("Eletricidade renovável injetada na rede em 2025, face ao consumo.\nA amarelo, mais do que o consumo: ", pct(p11$area), " do território, ", pct(p11$pop), " das pessoas."),
         caption = rodape("E-REDES (energia injetada e consumos, com dados da REN), DGT (CAOP 2025)", "Conta anual: a energia não é injetada à hora a que é consumida.")) +
    tema_noite() + theme(legend.position = "inside", legend.position.inside = c(1, 0.02), legend.justification = c(1, 0))
}

## ---- p11-dias ----
p11_dias <- function() {
  d <- p11$topo |> mutate(nome = paste0(concelho, if_else(concelho %in% com_bombagem, "*", "")), nome = forcats::fct_reorder(nome, -dias))
  ggplot(d, aes(dias, nome)) +
    geom_segment(aes(x = 0, xend = dias, yend = nome), colour = "#6b4d17", linewidth = 2.2, lineend = "round") + geom_point(colour = "#ffb52e", size = 4.4) +
    geom_text(aes(label = n_pt(dias, 1)), family = letra_forte, size = 12 / .pt, hjust = -0.55, colour = claro) +
    scale_x_continuous(limits = c(0, 16), expand = expansion(c(0.01, 0)), labels = NULL, breaks = NULL) +
    labs(title = "Quantos dias chegam\npara um ano de consumo",
         subtitle = "Dias de injeção de eletricidade renovável, ao ritmo médio de 2025, que\nigualam o consumo do concelho no ano inteiro.",
         x = NULL, y = NULL, caption = rodape("E-REDES (energia injetada e consumos, com dados da REN), ERSE, APREN", "* Tem central com bombagem, que também gasta eletricidade a elevar a água.")) +
    tema_noite_grafico() + theme(panel.grid.major = element_blank(), axis.text.y = element_text(size = 11, colour = claro, hjust = 1, margin = margin(r = 6)))
}

## ---- p11-robustez ----
# Outros anos, só a rede de distribuição, e o pior caso para o consumo que a E-REDES não atribui a
# nenhum concelho: somar a cada concelho todo o consumo por atribuir do seu distrito.
sem_conc <- ler_tratado("consumo_sem_concelho.csv")
p11$por_ano <- por_ano |> summarise(n = sum(injetada > consumo), injetada = sum(injetada) / 1e9, consumo = sum(consumo) / 1e9, .by = ano) |> arrange(ano)
p11$sempre <- por_ano |> summarise(k = sum(injetada > consumo), .by = dtmn) |> filter(k == n_distinct(por_ano$ano)) |> nrow()
p11$so_distribuicao <- sum(e25$injetada_distribuicao > e25$consumo)
p11$pior_caso <- e25 |> left_join(sem_conc |> filter(ano == 2025) |> select(distrito, por_atribuir = consumo), by = "distrito") |>
  summarise(n = sum(injetada > consumo + coalesce(por_atribuir, 0))) |> pull(n)
p11$por_atribuir <- sum(sem_conc$consumo[sem_conc$ano == 2025]) / (sum(e25$consumo) + sum(sem_conc$consumo[sem_conc$ano == 2025]))
por_mes <- energia |> filter(ano == 2025) |> summarise(n = sum(injetada > consumo), parte = sum(injetada) / sum(consumo), .by = mes) |> arrange(mes)

## ---- p11-gravar ----
if (!isTRUE(getOption("knitr.in.progress"))) {
  if (!file.exists("figuras/_relevo_post11.png") || Sys.getenv("MAPAS_REFAZER_3D") == "sim") fazer_relevo_p11()
  guardar(p11_relevo(), "post11_1_relevo.jpg")
  guardar(p11_comparar(), "post11_2_tres_concelhos.png")
  guardar(p11_mapa(), "post11_3_mapa.png")
  guardar(p11_dias(), "post11_4_dias.png")
}
