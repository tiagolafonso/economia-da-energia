# 99_montar_script_unico.R
# Junta os passos da pasta R/ num só ficheiro, analise_completa.R, que corre sozinho numa
# pasta vazia. Assim o script único nunca fica diferente do código dos relatórios.

partes <- c("00_config.R", "01_recolher.R", "02_preparar.R", "03_post1_populacao_autoconsumo.R",
            "04_post2_crescimento.R", "05_post3_carros_eletricos.R", "06_post4_postes.R",
            "07_post5_natal.R", "08_post6_candeeiros.R", "09_post7_apagao.R", "10_post8_agosto.R",
            "11_post9_contratos.R", "12_post10_lareira.R", "13_post11_renovaveis.R", "14_post12_minutos.R")
titulos <- c("Estilo e funções comuns", "Recolha dos dados", "Preparação e validação",
             "Post 1: população e autoconsumo", "Post 2: crescimento do autoconsumo",
             "Post 3: carros elétricos e autoconsumo", "Post 4: postes de baixa tensão",
             "Post 5: a noite de Natal", "Post 6: candeeiros, LED e lâmpadas de sódio",
             "Post 7: o apagão de 28 de abril de 2025", "Post 8: agosto nas aldeias",
             "Post 9: mais contratos de luz do que pessoas", "Post 10: onde a casa se aquece à lareira",
             "Post 11: concelhos que injetam mais do que consomem", "Post 12: minutos sem luz")

ler <- function(f) readLines(file.path("R", f), encoding = "UTF-8")
codigo <- lapply(partes, ler)
usados <- sort(unique(unlist(regmatches(unlist(codigo), gregexpr(
  "(?<=library\\()[A-Za-z0-9.]+|[A-Za-z][A-Za-z0-9.]+(?=::)", unlist(codigo), perl = TRUE)))))
base <- rownames(installed.packages(priority = "base"))
pacotes <- setdiff(usados, base)

cabecalho <- c(
  "# analise_completa.R",
  "# Mapas com dados abertos da E-REDES: recolha, preparação, validação e figuras, num só ficheiro.",
  "# Tiago L. Afonso, https://github.com/tiagolafonso/economia-da-energia",
  "#",
  "# Como correr: pôr este ficheiro numa pasta vazia, fazer dela a pasta de trabalho e correr tudo.",
  "# Descarrega cerca de 450 MB para dados/brutos e grava as figuras em figuras/.",
  "# Os relevos em 3D são a parte lenta. Para um ensaio rápido: Sys.setenv(MAPAS_AMOSTRAS = \"16\")",
  "#",
  "# Ficheiro gerado por R/99_montar_script_unico.R. Alterar os ficheiros da pasta R/, não este.",
  "",
  paste0("pacotes <- c(", paste0("\"", pacotes, "\"", collapse = ", "), ")") |> strwrap(100, exdent = 13),
  "em_falta <- setdiff(pacotes, rownames(installed.packages()))",
  "if (length(em_falta)) stop(\"Instalar primeiro: install.packages(c(\", paste0('\"', em_falta, '\"', collapse = \", \"), \"))\")",
  "dir.create(\"dados\", showWarnings = FALSE)")

corpo <- Map(\(linhas, titulo) {
  linhas <- linhas[!grepl("^if \\(!exists\\(\"tema_base\"\\)\\) source", linhas)]
  linhas <- sub("^## ---- (.+) ----$", "# \\1", linhas)
  regua <- strrep("#", 96)
  c("", regua, paste("#", titulo), regua, "", linhas[-1])
}, codigo, titulos)

writeLines(enc2utf8(c(cabecalho, unlist(corpo))), "analise_completa.R", useBytes = TRUE)
message("analise_completa.R: ", length(c(cabecalho, unlist(corpo))), " linhas; pacotes: ", paste(pacotes, collapse = ", "))
