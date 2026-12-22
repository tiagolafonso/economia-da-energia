# Biblioteca de pacotes só deste projeto, fora da pasta sincronizada com a nuvem
if (!nzchar(Sys.getenv("RENV_PATHS_LIBRARY_ROOT"))) {
  Sys.setenv(RENV_PATHS_LIBRARY_ROOT = file.path(
    tools::R_user_dir("mapas-e-redes", "cache"), "biblioteca"))
}
if (file.exists("renv/activate.R")) source("renv/activate.R")
