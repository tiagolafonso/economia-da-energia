# 02_preparar.R
# Junta os dados por freguesia (CAOP 2025) e por concelho, valida os totais e
# grava as tabelas pequenas que alimentam os mapas (dados/tratados).

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(sf); library(terra); library(nanoparquet)
})
sf_use_s2(FALSE)
options(scipen = 99)  # números por extenso nos CSV

dir_brutos <- Sys.getenv("MAPAS_BRUTOS", "dados/brutos")
dir_tratados <- "dados/tratados"
dir.create(dir_tratados, recursive = TRUE, showWarnings = FALSE)
crs_pt <- 3763  # ETRS89 / Portugal TM06, em metros

validacao <- list()
conferir <- function(teste, obtido, esperado, tolerancia = 0) {
  ok <- abs(obtido - esperado) <= tolerancia
  validacao[[length(validacao) + 1]] <<- data.frame(
    teste = teste, obtido = obtido, esperado = esperado, tolerancia = tolerancia, ok = ok)
  message(if (ok) "  ok  " else "  FALHA ", teste, ": ", format(obtido, big.mark = " "),
          " (esperado ", format(esperado, big.mark = " "), ")")
  invisible(ok)
}

abrir_zip <- function(zip) {
  pasta <- file.path(tempdir(), tools::file_path_sans_ext(basename(zip)))
  if (!dir.exists(pasta)) unzip(file.path(dir_brutos, zip), exdir = pasta)
  list.files(pasta, pattern = "\\.gpkg$", recursive = TRUE, full.names = TRUE)[1]
}

ler_eredes <- function(id) as_tibble(read_parquet(file.path(dir_brutos, paste0("eredes_", id, ".parquet"))))

# Pontos em WKB (1 byte de ordem, 4 de tipo, 8 + 8 de coordenadas) para matriz lon/lat
pontos_wkb <- function(x) {
  bytes <- matrix(unlist(x, use.names = FALSE), nrow = 21)
  stopifnot(all(bytes[1, ] == as.raw(1)))
  xy <- readBin(as.vector(bytes[6:21, ]), "double", n = 2 * ncol(bytes), endian = "little")
  matrix(xy, ncol = 2, byrow = TRUE, dimnames = list(NULL, c("lon", "lat")))
}

# 1. Limites administrativos ------------------------------------------------------------
caop <- abrir_zip("CAOP_Continente_2025-gpkg.zip")
freguesias <- st_read(caop, "cont_freguesias", quiet = TRUE) |> st_transform(crs_pt) |>
  transmute(dtmnfr, freguesia = designacao_simplificada, concelho = municipio,
            distrito = distrito_ilha, nuts3, area_km2 = area_ha / 100)
concelhos <- st_read(caop, "cont_municipios", quiet = TRUE) |> st_transform(crs_pt) |>
  transmute(dtmn, concelho = municipio, distrito = distrito_ilha, nuts3, area_km2 = area_ha / 100)
message("CAOP 2025: ", nrow(freguesias), " freguesias, ", nrow(concelhos), " concelhos")

# 2. Censos 2021 nas freguesias de 2025 --------------------------------------------------
# A Lei 25-A/2025 repôs freguesias agregadas em 2013. O INE publica os Censos com os limites
# de 2021, por isso soma-se a população das subsecções estatísticas dentro dos limites novos.
# Há 310 subsecções desenhadas com arcos de curva: o GDAL converte-as em polígonos simples.
bgri_simples <- tempfile(fileext = ".gpkg")
gdal_utils("vectortranslate", abrir_zip("BGRI21_CONT.zip"), bgri_simples, options = c(
  "-nlt", "MULTIPOLYGON", "-nlt", "CONVERT_TO_LINEAR", "-sql", paste(
    "SELECT DTMN21, DTMNFR21, N_INDIVIDUOS, N_ALOJAMENTOS_FAMILIARES, N_EDIFICIOS_CLASSICOS,",
    "N_EDIFICIOS_1_OU_2_PISOS, N_AGREGADOS_DOMESTICOS_PRIVADOS, N_ALOJAMENTOS_FAM_CLASS_RHABITUAL,",
    "N_ALOJAMENTOS_FAM_CLASS_VAGOS_OU_RESID_SECUNDARIA, geom FROM BGRI21_CONT")))
bgri <- st_read(bgri_simples, quiet = TRUE) |> st_transform(crs_pt)
names(bgri)[1:9] <- c("dtmn21", "dtmnfr21", "pop", "aloj", "edif", "edif_baixos", "familias", "habituais", "vagos_ou_secundarios")
ponto <- suppressWarnings(st_point_on_surface(st_make_valid(bgri)))
dentro <- st_intersects(ponto, freguesias)
idx <- vapply(dentro, \(i) if (length(i)) i[1] else NA_integer_, integer(1))
fora <- which(is.na(idx))
if (length(fora)) idx[fora] <- st_nearest_feature(ponto[fora, ], freguesias)
censos <- bgri |> st_drop_geometry() |> mutate(dtmnfr = freguesias$dtmnfr[idx])

pop_continente <- 9855909  # INE, Censos 2021, resultados definitivos, Continente
conferir("Censos 2021: população do continente na BGRI", sum(censos$pop), pop_continente)
grelha <- st_read(abrir_zip("GRID1K21_CONT.zip"), quiet = TRUE,
                  query = "SELECT GRD_ID2021, N_INDIVIDUOS, geom FROM GRID1K21_CONT")
conferir("Censos 2021: população do continente na grelha de 1 km", sum(grelha$N_INDIVIDUOS, na.rm = TRUE), pop_continente)
dif <- censos |> filter(substr(dtmnfr, 1, 4) != dtmn21) |> summarise(trocada = sum(pop))
conferir("População que muda de concelho com a junção espacial", dif$trocada, 0, tolerancia = 500)
iguais <- intersect(censos$dtmnfr21, freguesias$dtmnfr)
trocada <- censos |> filter(dtmnfr21 %in% iguais, dtmnfr != dtmnfr21) |> summarise(p = sum(pop))
conferir("População trocada entre freguesias sem alteração de código", trocada$p, 0, tolerancia = 20000)

pop_freg <- censos |> summarise(across(c(pop, aloj, edif, edif_baixos, familias), sum), .by = dtmnfr)

# 3. Autoconsumo (UPAC) ------------------------------------------------------------------
upac <- ler_eredes("8-total-upac-mensal") |>
  transmute(data, dtmn = codconcelho, dtmnfr = codfreguesia, nivel = nivel_de_tensao,
            escalao = escalao_de_potencia_instalada, tecnologia = tipo_de_tecnologia,
            n = numero_de_instalacoes, kw = potencia_instalada_upac_kw)
ult_upac <- max(upac$data)
message("UPAC: ", format(min(upac$data)), " a ", format(ult_upac))
sem_par <- upac |> filter(data == ult_upac, !dtmnfr %in% freguesias$dtmnfr) |>
  summarise(n = sum(n), .by = dtmnfr)
conferir("UPAC no último mês em freguesias sem par na CAOP 2025", sum(sem_par$n), 0, tolerancia = 5)
upac_freg <- upac |> filter(data == ult_upac) |>
  summarise(upac_n = sum(n), upac_kw = sum(kw), upac_n_ate4 = sum(n[escalao == "]0, 4]"]), .by = dtmnfr)

# 4. Pontos de ligação para carregamento de veículos elétricos --------------------------
ve <- ler_eredes("postos_carregamento_ves") |>
  transmute(trimestre, dtmn = coddistritoconcelho, dtmnfr = coddistritoconcelhofreguesia,
            kw_por_ligacao = potencia_maxima_admissivel, n = num_instalacoes)
ult_ve <- max(ve$trimestre)
message("Carregamento de VE: ", min(ve$trimestre), " a ", ult_ve)
sem_par_ve <- ve |> filter(trimestre == ult_ve, !dtmnfr %in% freguesias$dtmnfr) |> summarise(n = sum(n))
conferir("Pontos de ligação de VE sem par na CAOP 2025", sem_par_ve$n, 0, tolerancia = 5)
ve_freg <- ve |> filter(trimestre == ult_ve) |> summarise(ve_n = sum(n), .by = dtmnfr)

# 5. Contratos ativos: servem para achar freguesias servidas por outros distribuidores ---
cpe <- ler_eredes("20-caracterizacao-pes-contrato-ativo") |>
  transmute(dtmnfr = coddistritoconcelhofreguesia, tipo = tipo_de_instalacao, nivel = nivel_de_tensao, n = cpes)
cpe_freg <- cpe |> summarise(cpe = sum(n), cpe_dom = sum(n[tipo == "Doméstico"]), .by = dtmnfr)

# 6. Postes e postos de transformação -----------------------------------------------------
postes <- ler_eredes("apoios-baixa-tensao")
xy <- pontos_wkb(postes$geo_point_2d)
postes_xy <- terra::project(xy, from = "EPSG:4326", to = "EPSG:3763")
fv <- terra::vect(freguesias)
fv$i <- seq_len(nrow(fv))
raster_i <- terra::rasterize(fv, terra::rast(terra::ext(fv), resolution = 100, crs = "EPSG:3763"), "i", touches = TRUE)
i_poste <- terra::extract(raster_i, postes_xy)[, 1]
message("Postes: ", nrow(postes_xy), "; fora do continente: ", sum(is.na(i_poste)))
conferir("Postes fora dos limites do continente", sum(is.na(i_poste)), 0, tolerancia = 1000)
postes_freg <- tibble(dtmnfr = freguesias$dtmnfr[i_poste]) |> filter(!is.na(dtmnfr)) |> count(dtmnfr, name = "postes")

ptd <- ler_eredes("postos-transformacao-distribuicao")
xy_ptd <- terra::project(pontos_wkb(ptd$coordenadas_geo), from = "EPSG:4326", to = "EPSG:3763")
i_ptd <- terra::extract(raster_i, xy_ptd)[, 1]
conferir("Postos de transformação fora dos limites do continente", sum(is.na(i_ptd)), 0, tolerancia = 50)
ptd_tab <- tibble(x = xy_ptd[, 1], y = xy_ptd[, 2], dtmnfr = freguesias$dtmnfr[i_ptd],
                  kva = ptd$potencia_transformacao_kva, utilizacao = ptd$nivel_utilizacao)
ptd_freg <- ptd_tab |> filter(!is.na(dtmnfr)) |>
  summarise(ptd = n(), ptd_80 = sum(utilizacao %in% c("80%-99%", "+100%")), .by = dtmnfr)

# 7. Tabelas finais -----------------------------------------------------------------------
# Em algumas freguesias do Norte e Centro a baixa tensão é de outro distribuidor (cooperativas
# e outras entidades). Aí a E-REDES tem poucos contratos para as casas que existem, e as taxas
# por habitante não têm leitura. Regra: menos de 0,4 contratos, de qualquer tipo, por alojamento.
tab_freg <- freguesias |> st_drop_geometry() |>
  left_join(pop_freg, by = "dtmnfr") |> left_join(upac_freg, by = "dtmnfr") |>
  left_join(ve_freg, by = "dtmnfr") |> left_join(cpe_freg, by = "dtmnfr") |>
  left_join(postes_freg, by = "dtmnfr") |> left_join(ptd_freg, by = "dtmnfr") |>
  mutate(across(pop:ptd_80, \(x) coalesce(x, 0)),
         outro_distribuidor = cpe / aloj < 0.4, area_km2 = round(area_km2, 4),
         upac_kw = round(upac_kw, 2)) |>
  arrange(dtmnfr)
message("Freguesias servidas por outro distribuidor: ", sum(tab_freg$outro_distribuidor))

tab_conc <- concelhos |> st_drop_geometry() |> mutate(area_km2 = round(area_km2, 4)) |>
  left_join(tab_freg |>
              mutate(dtmn = substr(dtmnfr, 1, 4), pop_outro_distribuidor = if_else(outro_distribuidor, pop, 0)) |>
              summarise(across(c(pop, aloj, edif, edif_baixos, familias, ve_n, cpe, cpe_dom, postes, ptd, ptd_80,
                                 pop_outro_distribuidor), sum),
                        .by = dtmn), by = "dtmn") |> arrange(dtmn)

upac_conc_mes <- upac |> summarise(n = sum(n), kw = round(sum(kw), 2), .by = c(data, dtmn)) |> arrange(data, dtmn)
upac_cont_mes <- upac |> summarise(n = sum(n), kw = round(sum(kw), 2), .by = c(data, escalao)) |> arrange(data, escalao)
ve_conc_trim <- ve |> summarise(n = sum(n), .by = c(trimestre, dtmn)) |> arrange(trimestre, dtmn)
conferir("UPAC: soma dos concelhos igual ao total do último mês",
         sum(upac_conc_mes$n[upac_conc_mes$data == ult_upac]), sum(upac$n[upac$data == ult_upac]))
conferir("Concelhos com dados de UPAC em todos os meses",
         nrow(upac_conc_mes), 278 * n_distinct(upac$data))
conferir("Postes: soma das freguesias igual ao ficheiro", sum(tab_freg$postes), nrow(postes))

gravar <- function(x, nome) write.csv(x, file.path(dir_tratados, nome), row.names = FALSE, fileEncoding = "UTF-8")
gravar(tab_freg, "freguesias.csv"); gravar(tab_conc, "concelhos.csv")
gravar(upac_conc_mes, "upac_concelho_mes.csv"); gravar(upac_cont_mes, "upac_continente_mes.csv")
gravar(ve_conc_trim, "ve_concelho_trimestre.csv")

# 8. Limites simplificados, para os mapas ---------------------------------------------------
limites <- file.path(dir_tratados, "limites.gpkg")
if (file.exists(limites)) unlink(limites)
simples <- rmapshaper::ms_simplify(freguesias["dtmnfr"], keep = 0.03, keep_shapes = TRUE)
simples <- st_make_valid(simples) |> st_set_precision(1)
simples_conc <- simples |> mutate(dtmn = substr(dtmnfr, 1, 4)) |> group_by(dtmn) |> summarise(.groups = "drop")
st_write(simples, limites, "freguesias", quiet = TRUE)
st_write(simples_conc, limites, "concelhos", quiet = TRUE)
st_write(st_sf(nome = "Continente", geom = st_union(simples_conc)), limites, "continente", quiet = TRUE)

# 9. Matrizes para os relevos em 3D ----------------------------------------------------------
molde <- terra::rast(terra::ext(terra::vect(freguesias)) + 2000, resolution = 250, crs = "EPSG:3763")
postes_250 <- terra::rasterize(postes_xy, molde, fun = "length", background = 0)
terra::writeRaster(postes_250, file.path(dir_tratados, "postes_250m.tif"), overwrite = TRUE,
                   datatype = "INT2U", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2"))
conferir("Postes na matriz de 250 m", terra::global(postes_250, "sum")[1, 1], nrow(postes))

# A grelha do INE está em ETRS89-LAEA. Passa-se para o sistema dos mapas dividindo cada
# quadrícula em 100 partes iguais e somando-as em quadrículas de 1 km no sistema português.
g <- terra::vect(grelha[!is.na(grelha$N_INDIVIDUOS) & grelha$N_INDIVIDUOS > 0, ])
r <- terra::rasterize(g, terra::rast(terra::ext(g), resolution = 1000, crs = "EPSG:3035"), "N_INDIVIDUOS")
finos <- terra::as.data.frame(terra::disagg(r, 10) / 100, xy = TRUE, na.rm = TRUE)
finos_xy <- terra::project(as.matrix(finos[, 1:2]), from = "EPSG:3035", to = "EPSG:3763")
pop_1km <- terra::rasterize(finos_xy, terra::aggregate(molde, 4), values = finos[[3]], fun = "sum")
terra::writeRaster(pop_1km, file.path(dir_tratados, "populacao_1km.tif"), overwrite = TRUE,
                   datatype = "FLT4S", gdal = "COMPRESS=DEFLATE")
conferir("População na matriz de 1 km", terra::global(pop_1km, "sum", na.rm = TRUE)[1, 1], pop_continente, tolerancia = 500)

# 10. Quatro recortes de 12 x 12 km para ver os postes um a um -------------------------------
centros <- tibble(local = c("Lisboa", "Porto", "Covilhã", "Oleiros"),
                  lon = c(-9.1500, -8.6200, -7.5000, -7.9140), lat = c(38.7380, 41.1580, 40.2800, 39.9190))
cxy <- terra::project(as.matrix(centros[, c("lon", "lat")]), from = "EPSG:4326", to = "EPSG:3763")
recortes <- lapply(seq_len(nrow(centros)), \(i) {
  d <- sweep(postes_xy, 2, cxy[i, ])
  d <- d[abs(d[, 1]) <= 6000 & abs(d[, 2]) <= 6000, , drop = FALSE]
  data.frame(local = centros$local[i], x = round(d[, 1]), y = round(d[, 2]))
}) |> bind_rows()
gravar(recortes, "postes_recortes.csv")
print(count(recortes, local))

# 11. Luminárias de iluminação pública ------------------------------------------------------
# É uma fotografia do mês da recolha. Em parte do cadastro a tecnologia não está definida (em
# Lisboa, em quase todo), por isso o peso do LED é sempre sobre as luminárias com tecnologia.
lum <- ler_eredes("cadastro_iluminacao_publica") |>
  transmute(dtmn = coddistritoconcelho, dtmnfr = coddistritoconcelhofreguesia, lum = luminarias,
            kw = coalesce(potencia_instalada_total, 0) / 1000,
            tipo = case_when(tipo_de_lampada == "LED" ~ "led", tipo_de_lampada == "Sódio" ~ "sodio",
                             grepl("definido", tipo_de_lampada) ~ "nd", TRUE ~ "outras"))
alargar <- function(d, chave) d |> summarise(lum = sum(lum), kw = round(sum(kw), 2), .by = all_of(c(chave, "tipo"))) |>
  pivot_wider(names_from = tipo, values_from = c(lum, kw), values_fill = 0) |>
  mutate(lum = lum_led + lum_sodio + lum_outras + lum_nd, .after = 1) |> select(-kw_nd) |> arrange(.data[[chave]])
lum_freg <- lum |> filter(dtmnfr %in% freguesias$dtmnfr) |> alargar("dtmnfr")
lum_conc <- alargar(lum, "dtmn")
conferir("Luminárias em freguesias sem par na CAOP 2025", sum(lum$lum) - sum(lum_freg$lum), 0, tolerancia = 5000)
conferir("Luminárias: soma dos concelhos igual ao ficheiro", sum(lum_conc$lum), sum(lum$lum))
gravar(lum_freg, "luminarias_freguesia.csv"); gravar(lum_conc, "luminarias_concelho.csv")

# 12. Consumo nacional de 15 em 15 minutos ----------------------------------------------------
# A hora é a hora legal e marca o fim de cada quarto de hora. No dia em que a hora adianta, o
# ficheiro traz a zero a hora que não existe: sai daqui. No dia em que atrasa há 100 quartos.
nacional <- ler_eredes("consumo-total-nacional") |>
  transmute(data = as.Date(date), hora = time, across(c(bt, mt, at, mat, total), \(x) as.integer(round(x)))) |>
  filter(total > 0) |> distinct() |> arrange(data, hora)
por_dia <- count(nacional, data)
hora_muda <- as.Date(c("2023-03-26", "2024-03-31", "2025-03-30", "2026-03-29", "2023-10-29", "2024-10-27", "2025-10-26", "2026-10-25"))
conferir("Consumo nacional: dias incompletos", sum(por_dia$n != 96 & !por_dia$data %in% c(hora_muda, max(por_dia$data))), 0, tolerancia = 5)
conferir("Consumo nacional: dias em falta", as.integer(diff(range(nacional$data))) + 1 - nrow(por_dia), 0)
conferir("Consumo nacional, 1.º trimestre de 2025 (TWh; REN: 14,1)",
         round(sum(nacional$total[nacional$data >= "2025-01-01" & nacional$data <= "2025-03-31"]) / 1e9, 2), 14.1, tolerancia = 0.1)
nanoparquet::write_parquet(nacional, file.path(dir_tratados, "consumo_nacional_15min.parquet"), compression = "zstd")

# 13. Consumo mensal em baixa tensão -----------------------------------------------------------
mensal_bt <- ler_eredes("3-consumos-faturados-por-municipio-ultimos-10-anos") |>
  filter(nivel_de_tensao == "Baixa Tensão") |>
  transmute(ano = as.integer(ano), mes = as.integer(mes), dtmn = coddistritoconcelho,
            dtmnfr21 = coddistritoconcelhofreguesia, nome = freguesia, kwh = energia_ativa_kwh)
bt_conc_mes <- mensal_bt |> filter(dtmn %in% concelhos$dtmn) |>
  summarise(kwh = round(sum(kwh)), .by = c(ano, mes, dtmn)) |> arrange(ano, mes, dtmn)
conferir("Consumo mensal: concelhos com dados em todos os meses", nrow(bt_conc_mes), 278 * nrow(distinct(mensal_bt, ano, mes)))
conferir("Consumo mensal em BT fora dos concelhos (%, categoria OUTROS)",
         round(100 * (1 - sum(bt_conc_mes$kwh) / sum(mensal_bt$kwh)), 4), 0, tolerancia = 0.01)
gravar(bt_conc_mes, "consumo_bt_concelho_mes.csv")

# Agosto face à média de julho e setembro, por dia, em cinco verões (2021 a 2025). Usa-se a
# divisão de freguesias de 2021, a mesma dos Censos e a dos dados da E-REDES até abril de 2026. O
# índice é a mediana dos cinco anos, para que um mês fora do normal não mande no resultado.
dias_mes <- c("7" = 31, "8" = 31, "9" = 30)
freg21 <- censos |> mutate(outro = dtmnfr %in% tab_freg$dtmnfr[tab_freg$outro_distribuidor]) |>
  summarise(outro_distribuidor = sum(aloj[outro]) > 0.5 * sum(aloj), pop = sum(pop), aloj = sum(aloj),
            habituais = sum(habituais), vagos_ou_secundarios = sum(vagos_ou_secundarios), .by = dtmnfr21)
verao <- mensal_bt |> filter(ano %in% 2021:2025, mes %in% 7:9) |>
  summarise(dia = sum(kwh) / dias_mes[[as.character(mes[1])]], .by = c(dtmnfr21, ano, mes)) |>
  pivot_wider(names_from = mes, values_from = dia, names_prefix = "m") |> mutate(julset = (m7 + m9) / 2)
agosto <- verao |> summarise(kwh_dia_agosto = round(mean(m8), 1), kwh_dia_julset = round(mean(julset), 1),
                             indice = round(100 * median(m8 / julset), 4), .by = dtmnfr21) |>
  left_join(verao |> transmute(dtmnfr21, ano, i = round(100 * m8 / julset, 4)) |>
              pivot_wider(names_from = ano, values_from = i, names_prefix = "indice_"), by = "dtmnfr21")
nomes21 <- ler_eredes("3-consumos-faturados-por-municipio-ultimos-10-anos") |> filter(ano == "2025") |>
  distinct(dtmnfr21 = coddistritoconcelhofreguesia, nome = freguesia) |> distinct(dtmnfr21, .keep_all = TRUE) |>
  left_join(st_drop_geometry(freguesias) |> select(dtmnfr21 = dtmnfr, freguesia), by = "dtmnfr21") |>
  mutate(freguesia = coalesce(freguesia, nome)) |> select(-nome)
tab_agosto <- freg21 |> left_join(agosto, by = "dtmnfr21") |> left_join(nomes21, by = "dtmnfr21") |>
  mutate(dtmn = substr(dtmnfr21, 1, 4)) |> left_join(st_drop_geometry(concelhos) |> select(dtmn, concelho, distrito), by = "dtmn") |>
  relocate(freguesia, concelho, distrito, .after = dtmnfr21) |> relocate(outro_distribuidor, .after = last_col()) |> select(-dtmn) |> arrange(dtmnfr21)
sem_bt <- filter(tab_agosto, is.na(indice))
message("Freguesias de 2021 sem consumo em BT na E-REDES: ", nrow(sem_bt), " (", paste0(sem_bt$freguesia, ", ", sem_bt$concelho, collapse = "; "), ")")
conferir("Agosto: freguesias de 2021 na tabela", nrow(tab_agosto), 2882)
conferir("Agosto: freguesias sem consumo em BT que não são de outro distribuidor", sum(!sem_bt$outro_distribuidor), 0)
conferir("Agosto: população das freguesias de 2021", sum(tab_agosto$pop), pop_continente)
gravar(tab_agosto, "agosto_freguesia.csv")

# 14. Limites das freguesias de 2021, a partir das subsecções dos Censos -----------------------
f21 <- terra::aggregate(terra::vect(bgri["dtmnfr21"]), by = "dtmnfr21", count = FALSE)
f21 <- st_as_sf(f21)["dtmnfr21"] |> st_cast("MULTIPOLYGON", warn = FALSE)
f21 <- rmapshaper::ms_simplify(f21, keep = 0.02, keep_shapes = TRUE) |> st_make_valid() |> st_set_precision(1)
conferir("Limites: freguesias de 2021", nrow(f21), 2882)
st_write(f21, limites, "freguesias_2021", quiet = TRUE)

# 15. Contadores inteligentes -------------------------------------------------------------------
# Contratos domésticos e não domésticos em baixa tensão normal, com e sem contador inteligente. Por
# concelho em todos os meses e por freguesia só no último, porque os códigos mudaram em 2026.
emi <- ler_eredes("21-contadores-de-energia") |>
  transmute(data = as.Date(data), dtmn = coddistritoconcelho, dtmnfr = coddistritoconcelhofreguesia,
            tem = inclui_emi == "Sim", n = cpes)
ult_emi <- max(emi$data)
contar_emi <- function(d, chave) d |> summarise(com = sum(n[tem]), sem = sum(n[!tem]), .by = all_of(chave)) |>
  arrange(across(all_of(chave)))
emi_conc_mes <- emi |> filter(dtmn %in% concelhos$dtmn) |> contar_emi(c("data", "dtmn"))
emi_freg <- emi |> filter(data == ult_emi, dtmnfr %in% freguesias$dtmnfr) |> contar_emi("dtmnfr")
btn <- cpe |> filter(nivel == "Baixa Tensão Normal", tipo %in% c("Doméstico", "Não Doméstico"))
conferir("Contadores: concelhos com dados em todos os meses", nrow(emi_conc_mes), 278 * n_distinct(emi$data))
conferir("Contadores no último mês: iguais aos contratos domésticos e não domésticos em BTN",
         sum(emi$n[emi$data == ult_emi]), sum(btn$n), tolerancia = 100)
conferir("Contadores no último mês em freguesias sem par na CAOP 2025",
         sum(emi$n[emi$data == ult_emi]) - sum(emi_freg$com, emi_freg$sem), 0, tolerancia = 100)
gravar(emi_conc_mes, "contadores_concelho_mes.csv"); gravar(emi_freg, "contadores_freguesia.csv")

# 16. Aquecimento das casas (Censos 2021) ---------------------------------------------------------
# Tipo de aquecimento usado com mais frequência em cada alojamento de residência habitual, nas
# freguesias de 2021. Junta-se o consumo de inverno em baixa tensão (dezembro a fevereiro) face ao de
# abril, maio e outubro, em kWh por dia. O índice é a mediana de cinco invernos.
dias_do_mes <- function(ano, mes) c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[mes] + (mes == 2 & ano %% 4 == 0)
ler_ine <- function(ficheiro) {
  x <- jsonlite::fromJSON(file.path(dir_brutos, ficheiro), simplifyVector = FALSE)[[1]]
  bind_rows(lapply(x$Dados[[1]], \(l) as_tibble(l[!vapply(l, is.null, logical(1))]))) |> mutate(valor = as.numeric(valor))
}
tipos_aq <- c("T" = "total", "1" = "central", "2" = "lareira", "3" = "recuperador", "4" = "moveis", "5" = "fixos", "6" = "nenhum")
aq <- ler_ine("ine_0011526_aquecimento_2021.json") |> filter(geocod %in% freg21$dtmnfr21) |>
  transmute(dtmnfr21 = geocod, tipo = tipos_aq[dim_3], valor) |>
  pivot_wider(names_from = tipo, values_from = valor, values_fill = 0) |> select(dtmnfr21, all_of(unname(tipos_aq)))
estacoes <- mensal_bt |> filter(ano %in% 2020:2025, mes %in% c(12, 1, 2, 4, 5, 10)) |>
  mutate(estacao = if_else(mes %in% c(12, 1, 2), "inverno", "meia"), inverno_de = if_else(mes == 12, ano + 1L, ano),
         dias = dias_do_mes(ano, mes)) |> filter(inverno_de %in% 2021:2025)
sazonal <- estacoes |> summarise(kwh = sum(kwh), .by = c(dtmnfr21, inverno_de, estacao, mes, dias)) |>
  summarise(dia = sum(kwh) / sum(dias), .by = c(dtmnfr21, inverno_de, estacao)) |>
  pivot_wider(names_from = estacao, values_from = dia)
inverno <- sazonal |> summarise(kwh_dia_inverno = round(mean(inverno), 1), kwh_dia_meia = round(mean(meia), 1),
                                indice_inverno = round(100 * median(inverno / meia), 4), .by = dtmnfr21)
tab_aq <- tab_agosto |> select(dtmnfr21, freguesia, concelho, distrito, pop, outro_distribuidor) |>
  left_join(aq, by = "dtmnfr21") |> left_join(inverno, by = "dtmnfr21") |> arrange(dtmnfr21)
conferir("Aquecimento: alojamentos iguais aos de residência habitual da BGRI", sum(tab_aq$total), sum(freg21$habituais))
conferir("Aquecimento: soma dos tipos igual ao total em todas as freguesias",
         sum(rowSums(tab_aq[unname(tipos_aq[-1])]) != tab_aq$total), 0)
gravar(tab_aq, "aquecimento_freguesia.csv")
# Em 2011 os Censos perguntaram também a fonte de energia. Serve para saber o que ardia nas lareiras.
aq11 <- ler_ine("ine_0006297_aquecimento_2011.json") |> filter(geocod == "1") |> transmute(aquecimento = dim_3_t, energia = dim_4_t, alojamentos = valor)
gravar(aq11, "aquecimento_2011_continente.csv")

# 17. Energia renovável injetada na rede e consumo, por concelho e mês -------------------------------
# A injeção inclui a das centrais com bombagem. O consumo junta todos os níveis de tensão. A E-REDES
# guarda numa categoria OUTROS, por distrito, o consumo que não pode mostrar por concelho.
injetada <- ler_eredes("dataset36_energia_injectada_rede") |>
  transmute(ano = as.integer(ano), mes = as.integer(mes), dtmn = con_code, rede = if_else(fonte == "REN", "transporte", "distribuicao"),
            kwh = coalesce(energia_injetada, 0))
anos_inj <- sort(unique(injetada$ano))
mensal <- ler_eredes("3-consumos-faturados-por-municipio-ultimos-10-anos") |>
  transmute(ano = as.integer(ano), mes = as.integer(mes), dtmn = coddistritoconcelho, distrito, kwh = energia_ativa_kwh) |>
  filter(ano %in% anos_inj)
energia <- mensal |> filter(dtmn %in% concelhos$dtmn) |> summarise(consumo = round(sum(kwh)), .by = c(ano, mes, dtmn)) |>
  left_join(injetada |> summarise(kwh = round(sum(kwh)), .by = c(ano, mes, dtmn, rede)) |>
              pivot_wider(names_from = rede, values_from = kwh, names_prefix = "injetada_"), by = c("ano", "mes", "dtmn")) |>
  mutate(across(starts_with("injetada"), \(x) coalesce(x, 0))) |>
  select(ano, mes, dtmn, injetada_distribuicao, injetada_transporte, consumo) |> arrange(ano, mes, dtmn)
sem_concelho <- mensal |> filter(!dtmn %in% concelhos$dtmn) |> summarise(consumo = round(sum(kwh)), .by = c(ano, distrito)) |> arrange(ano, distrito)
twh <- function(x) round(sum(x) / 1e9, 2)
em_2025 <- filter(energia, ano == 2025)
conferir("Energia e consumo: concelhos com dados em todos os meses", nrow(energia), 278 * 12 * length(anos_inj))
conferir("Energia injetada fora dos concelhos (kWh)", sum(injetada$kwh) - sum(energia$injetada_distribuicao, energia$injetada_transporte), 0, tolerancia = 1e4)
conferir("Energia injetada em 2025 (TWh; APREN, com dados da REN: renovável 36,95 e bombagem 4,08)",
         twh(c(em_2025$injetada_distribuicao, em_2025$injetada_transporte)), 41.03, tolerancia = 3)
conferir("Miranda do Douro, rede de transporte, 2025 (GWh; APREN: Miranda, Picote e Picote II, 2090)",
         round(sum(em_2025$injetada_transporte[em_2025$dtmn == "0406"]) / 1e6), 2090, tolerancia = 2)
conferir("Consumo de 2025 sem concelho atribuído (% do total)",
         round(100 * sum(sem_concelho$consumo[sem_concelho$ano == 2025]) / sum(mensal$kwh[mensal$ano == 2025]), 2), 0, tolerancia = 2)
gravar(energia, "energia_concelho_mes.csv"); gravar(sem_concelho, "consumo_sem_concelho.csv")

# 18. Continuidade de serviço ------------------------------------------------------------------------
# SAIDI: minutos por ano sem luz, em média, por cliente de baixa tensão. SAIFI: número de interrupções.
# Contam as interrupções com mais de 3 minutos, previstas e acidentais. Os eventos que a ERSE
# classifica como excecionais, como o apagão de 28 de abril de 2025, não entram.
clientes_bt <- cpe |> filter(grepl("Baixa", nivel)) |> mutate(dtmn = substr(dtmnfr, 1, 4)) |>
  summarise(contratos_bt = sum(n), .by = dtmn)
continuidade <- ler_eredes("12-continuidade-de-servico-indicadores-gerais-de-continuidade-de-servico") |>
  filter(zona_rqs == "Concelho") |>
  transmute(ano = as.integer(ano), dtmn = codigo_concelho, saidi_bt = round(saidi_bt_min, 4), saifi_bt = round(saifi_bt_num, 4)) |>
  left_join(clientes_bt, by = "dtmn") |> arrange(ano, dtmn)
conferir("Continuidade: concelhos com dados em todos os anos", nrow(continuidade), 278 * n_distinct(continuidade$ano))
c25 <- filter(continuidade, ano == 2025)
conferir("SAIDI BT de 2025, média pelos contratos (minutos; ERSE, sem eventos excecionais: 87,83)",
         round(weighted.mean(c25$saidi_bt, c25$contratos_bt), 2), 87.83, tolerancia = 1)
gravar(continuidade, "continuidade_concelho_ano.csv")

write.csv(bind_rows(validacao), "dados/validacao.csv", row.names = FALSE, fileEncoding = "UTF-8")
if (!all(bind_rows(validacao)$ok)) stop("Há validações falhadas: ver dados/validacao.csv")
message("Dados prontos em ", dir_tratados)
