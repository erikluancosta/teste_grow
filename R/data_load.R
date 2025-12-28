load_admin_shapes <- function(data_dir = "data",
                              adm1_base = "adm1",
                              adm2_base = "adm2") {
  
  read_any_sf <- function(base) {
    candidates <- file.path(data_dir, paste0(base, c(".rds", ".gpkg", ".geojson", ".shp")))
    existing <- candidates[file.exists(candidates)]
    
    if (length(existing) == 0) return(NULL)
    
    path <- existing[1]
    ext  <- tools::file_ext(path)
    
    if (tolower(ext) == "rds") {
      obj <- readRDS(path)
      return(obj)
    }
    
    if (!requireNamespace("sf", quietly = TRUE)) {
      stop("Pacote 'sf' é necessário para ler arquivos espaciais (gpkg/geojson/shp).")
    }
    
    sf::st_read(path, quiet = TRUE)
  }
  
  adm1 <- read_any_sf(adm1_base)
  adm2 <- read_any_sf(adm2_base)
  
  # Retorna mesmo que esteja NULL, para o app não “morrer” aqui.
  list(adm1 = adm1, adm2 = adm2)
}
