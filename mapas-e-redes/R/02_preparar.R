# 02_preparar.R
# Junta os dados por freguesia (CAOP 2025) e por concelho, valida os totais e
# grava as tabelas pequenas que alimentam os mapas (dados/tratados).

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(sf); library(terra); library(nanoparquet)
})
sf_use_s2(FALSE)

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
    "N_EDIFICIOS_1_OU_2_PISOS, N_AGREGADOS_DOMESTICOS_PRIVADOS, geom FROM BGRI21_CONT")))
bgri <- st_read(bgri_simples, quiet = TRUE) |> st_transform(crs_pt)
names(bgri)[1:7] <- c("dtmn21", "dtmnfr21", "pop", "aloj", "edif", "edif_baixos", "familias")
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
cpe_freg <- cpe |> summarise(cpe = sum(n), cpe_dom = sum(n[grepl("Dom", tipo)]), .by = dtmnfr)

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
# e outras entidades). Aí a E-REDES tem poucos contratos domésticos para as casas que existem,
# e as taxas por habitante não têm leitura. Regra: menos de 0,4 contratos por alojamento.
tab_freg <- freguesias |> st_drop_geometry() |>
  left_join(pop_freg, by = "dtmnfr") |> left_join(upac_freg, by = "dtmnfr") |>
  left_join(ve_freg, by = "dtmnfr") |> left_join(cpe_freg, by = "dtmnfr") |>
  left_join(postes_freg, by = "dtmnfr") |> left_join(ptd_freg, by = "dtmnfr") |>
  mutate(across(pop:ptd_80, \(x) coalesce(x, 0)),
         outro_distribuidor = cpe_dom / aloj < 0.4, area_km2 = round(area_km2, 4),
         upac_kw = round(upac_kw, 2)) |>
  select(-cpe) |> arrange(dtmnfr)
message("Freguesias servidas por outro distribuidor: ", sum(tab_freg$outro_distribuidor))

tab_conc <- concelhos |> st_drop_geometry() |> mutate(area_km2 = round(area_km2, 4)) |>
  left_join(tab_freg |>
              mutate(dtmn = substr(dtmnfr, 1, 4), pop_outro_distribuidor = if_else(outro_distribuidor, pop, 0)) |>
              summarise(across(c(pop, aloj, edif, edif_baixos, familias, ve_n, cpe_dom, postes, ptd, ptd_80,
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

write.csv(bind_rows(validacao), "dados/validacao.csv", row.names = FALSE, fileEncoding = "UTF-8")
if (!all(bind_rows(validacao)$ok)) stop("Há validações falhadas: ver dados/validacao.csv")
message("Dados prontos em ", dir_tratados)
