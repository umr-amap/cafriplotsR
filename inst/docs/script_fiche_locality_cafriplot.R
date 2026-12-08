## =============================================================================
## Fiche de synthèse par localité – réseau cafriPlot
## -----------------------------------------------------------------------------
## Produit une fiche A4 paysage (PDF) résumant les données collectées sur une
## localité : chiffres clés, carte des parcelles, structure diamétrique,
## espèces dominantes et tableau par parcelle (mortalité, croissance).
## Destinée aux conservateurs (3e atelier de suivi du MoU IRD – MINFOF).
##
## Usage : modifier la section PARAMÈTRES puis sourcer le script.
## Dépendances : CafriplotsR, dplyr, ggplot2, sf, grid, png
## =============================================================================

library(CafriplotsR)
library(dplyr)
library(ggplot2)
library(grid)
library(rcites)

## ---- PARAMÈTRES -------------------------------------------------------------

locality   <- "Deng"                                  # locality_name dans la base
site_title <- "Deng Deng"                                  # titre de la fiche
site_sub   <- "Parc National de Deng Deng"       # sous-titre
methods    <- c("1ha-IRD", "phenological_observatory")   # méthodes extraites
perm_method <- "1ha-IRD"                                 # méthode des parcelles permanentes
pheno_method <- "phenological_observatory"
min_dbh_cm <- 10                                         # seuil des statistiques de structure
mou_date   <- as.Date("2023-07-10")                      # signature du MoU (compte des inventaires depuis)
bottom_left_panel <- "timeline"                          # "timeline" (chronologie) ou "diam" (structure)
use_carbon <- TRUE                                       # carbone stocké via BIOMASS (Chave et al. 2014)
carbon_fraction <- 0.47                                  # fraction de carbone de la biomasse (GIEC)
use_iucn   <- TRUE                                       # statuts Liste rouge UICN (relayés par l'API GBIF, sans clé)

root_dir <- "D:/MonDossierR/database.transects/plotsdatabase"
logo_files <- file.path(root_dir, "vignettes/images",
                        c("logo_minfof.png", "logo_ird.png", "logo_uy1.png", "logo_labosyste.png",
                          "logo_dycofac.png", "cafriPlot_logo.png"))
## QR codes « Pour en savoir plus » (package qrcode)
qr_links <- c("cafriplot.net" = "https://www.cafriplot.net/",
              "canobs.net"    = "https://canobs.net/")
out_pdf <- file.path(root_dir, "inst/docs",
                     paste0("fiche_", tolower(gsub("\\W+", "_", locality)), ".pdf"))
iucn_cache <- file.path(root_dir, "inst/docs/iucn_status_cache.csv")  # cache partagé entre localités
use_cites  <- FALSE                                      # annexes CITES via Species+ (lent : ~6 min la 1re fois)
## Jeton Species+ : à mettre dans .Renviron (usethis::edit_r_environ()) sous la forme
## SPECIESPLUS_TOKEN=xxxx, puis redémarrer R. Ne pas l'écrire dans le script.
cites_cache <- file.path(root_dir, "inst/docs/cites_status_cache.csv")

## Cartes : vue d'ensemble du réseau + zoom sur la localité, avec fond de carte
overview_country  <- "Cameroon"                 # parcelles cafriPlot affichées sur la carte d'ensemble
basemap_overview  <- "Esri.WorldTopoMap"        # fond de la carte d'ensemble (relief, frontières, villes)
basemap_zoom      <- "Esri.WorldImagery"        # fond du zoom (image satellite)
tiles_cache       <- file.path(root_dir, "inst/docs/tiles_cache")   # tuiles en cache (1er lancement : internet requis)

## Palette (cohérente avec la présentation de l'atelier)
pal <- c(forest = "#1F3D2B", leaf = "#4E7A3A", moss = "#8DB26B",
         amber = "#D98E04", grey = "#7B8580", mist = "#EEF3EC", ink = "#1E2622")


## ---- 1. EXTRACTION ----------------------------------------------------------

extract_locality <- function(locality, methods, perm_method) {

  dataset <- query_plots(locality_name = locality,
                         extract_individuals = TRUE,
                         extract_coordinates = TRUE,
                         output_style = "full",
                         method = methods, remove_ids = F,
                         traits_to_genera = TRUE)   # densité du bois complétée au genre

  permanent_plots <- dataset$metadata %>%
    filter(method == perm_method)

  # compute_growth() s'arrête si moins de 2 inventaires :
  # on capture l'erreur pour que la fiche reste produite.
  safe <- function(expr) tryCatch(expr, error = function(e) {
    message("  -> ", conditionMessage(e)); NULL
  })

  # Dates de TOUS les inventaires : query_plots() ne renvoie census_features
  # qu'avec show_multiple_census = TRUE (sinon seuls premier/dernier sont connus)
  cens <- safe({
    cq <- query_plots(locality_name = locality, method = methods,
                      extract_individuals = FALSE, show_multiple_census = TRUE,
                      remove_ids = FALSE, interactive = FALSE, output_style = "full",
                      feature_filters = list(data_provider = "Cafri"))
    cf <- if (is.data.frame(cq)) NULL else (cq$census_features %||% cq$censuses)
    # on ne garde que les parcelles de la localité (cq peut en contenir d'autres)
    if (is.data.frame(cf) && "id_table_liste_plots" %in% names(cf))
      cf <- cf[cf$id_table_liste_plots %in% dataset$metadata$id_liste_plots, , drop = FALSE]
    else if (is.data.frame(cf) && "plot_name" %in% names(cf))
      cf <- cf[cf$plot_name %in% dataset$metadata$plot_name, , drop = FALSE]
    if (is.data.frame(cf) && nrow(cf) > 0) cf else NULL
  })
  # La chronologie lit ext$dataset$census_features (voir census_dates()) :
  # on y range la table issue de cq, absente de `dataset` (extrait sans show_multiple_census)
  if (!is.null(cens)) {
    dataset$census_features <- cens
    message("  -> ", nrow(cens), " inventaires datés pour ",
            length(unique(cens$plot_name %||% cens$id_table_liste_plots)), " parcelle(s) (census_features)")
  } else {
    message("  -> dates intermédiaires des inventaires non trouvées (premier/dernier seulement)")
  }

  growths   <- safe(compute_growth(plot_ids = permanent_plots$id_liste_plots))
  # Mortalité et recrutement : paires d'inventaires successifs (une ligne par
  # individu et par paire), statut vital lu dans stem_status_0 / stem_status_1
  extract_dynamics <- safe(query_plots(plot_name = permanent_plots$plot_name,
                                       output_style = "census_pairs",
                                       extract_individuals = TRUE))
  pairs <- if (is.null(extract_dynamics)) NULL
           else if (is.data.frame(extract_dynamics)) extract_dynamics
           else extract_dynamics$individuals
  mortality <- if (is.data.frame(pairs)) safe(compute_dynamics(pairs, min_dbh_cm)) else NULL

  # Toutes les parcelles cafriPlot du pays (métadonnées seules) pour la carte d'ensemble
  all_plots <- safe({
    ap <- query_plots(country = overview_country, extract_individuals = FALSE,
                  interactive = FALSE, remove_ids = FALSE, feature_filters = list(data_provider = "Cafri"), output_style = "full")
    if (!is.data.frame(ap)) ap <- ap$metadata
    ap %>% filter(!is.na(ddlat), !is.na(ddlon)) %>%
      distinct(plot_name, .keep_all = TRUE) %>%
      select(any_of(c("plot_name", "method", "locality_name", "ddlat", "ddlon")))
  })

  list(dataset = dataset, permanent_plots = permanent_plots,
       growths = growths, mortality = mortality, pairs = pairs, all_plots = all_plots)
}


## ---- 2. CALCULS -------------------------------------------------------------

## Mortalité et recrutement à partir de la sortie « census_pairs » de query_plots()
## (une ligne par individu et par paire d'inventaires successifs d'une parcelle).
##  - effectif initial : vivant à l'inventaire 0 (dbh_0 >= seuil, statut non mort)
##  - mort : vivant à 0 et stem_status_1 = "dead" ou "presumed_dead"
##  - recrue : absent ou < seuil à 0, vivant et >= seuil à 1
## Taux annuels (Sheil et al. 1995) :
##  m = 1 - ((N0 - D) / N0)^(1/t)        r = 1 - (S / (S + R))^(1/t)
compute_dynamics <- function(pairs, min_dbh_cm = 10) {
  d0 <- pick_col(pairs, c("dbh_0", "stem_diameter_0"))
  d1 <- pick_col(pairs, c("dbh_1", "stem_diameter_1"))
  s0 <- pick_col(pairs, c("stem_status_0"))
  s1 <- pick_col(pairs, c("stem_status_1"))
  if (is.null(d0) || is.null(d1) || is.null(s1))
    stop("colonnes dbh_0 / dbh_1 / stem_status_1 absentes de la sortie census_pairs")
  sp  <- pick_col(pairs, c("species", "tax_sp_level"))
  fam <- pick_col(pairs, c("family", "tax_fam"))
  dead_st <- c("dead", "presumed_dead")
  # Identifiant de la paire : le style census_pairs ne garde pas census_name_0/1,
  # mais garde les dates (date_census_0 / date_census_1) et l'intervalle (time, en jours)
  c0 <- pick_col(pairs, c("census_name_0", "date_census_0", "date_census0"))
  c1 <- pick_col(pairs, c("census_name_1", "date_census_1", "date_census1"))
  if (is.null(c0) || is.null(c1))
    stop("ni census_name_0/1 ni date_census_0/1 dans la sortie census_pairs")
  t_days <- if ("time" %in% names(pairs)) suppressWarnings(as.numeric(pairs$time))
            else as.numeric(as.Date(pairs[[c1]]) - as.Date(pairs[[c0]]))
  pairs$.pair <- paste(as.character(pairs[[c0]]), as.character(pairs[[c1]]), sep = " -> ")
  pairs$.tdays <- t_days
  p <- pairs %>%
    mutate(.d0 = suppressWarnings(as.numeric(.data[[d0]])),
           .d1 = suppressWarnings(as.numeric(.data[[d1]])),
           .s0 = if (!is.null(s0)) as.character(.data[[s0]]) else NA_character_,
           .s1 = as.character(.data[[s1]]),
           .t  = .tdays / 365.25,
           census_pair = .pair,
           alive0  = !is.na(.d0) & .d0 >= min_dbh_cm & !(.s0 %in% dead_st),
           died    = alive0 & .s1 %in% dead_st,
           surv    = alive0 & !died,
           recruit = (is.na(.d0) | .d0 < min_dbh_cm) & !is.na(.d1) & .d1 >= min_dbh_cm &
                     !(.s1 %in% dead_st))
  summary <- p %>%
    group_by(plot_name, census_pair) %>%
    summarise(t_yr = stats::median(.t, na.rm = TRUE),
              N_outset = sum(alive0), N_dead = sum(died),
              N_survivor = sum(surv), N_recruits = sum(recruit),
              N_presumed_dead = sum(died & .s1 == "presumed_dead"),
              .groups = "drop") %>%
    filter(N_outset > 0, is.finite(t_yr), t_yr > 0) %>%
    mutate(mortality_percent_yr   = 100 * (1 - ((N_outset - N_dead) / N_outset)^(1 / t_yr)),
           recruitment_percent_yr = 100 * (1 - (N_survivor / (N_survivor + N_recruits))^(1 / t_yr)))
  dead_individuals <- p %>% filter(died) %>%
    transmute(plot_name, census_pair, dbh_at_death_cm = .d0, stem_status_1 = .s1,
              tax_sp_level = if (!is.null(sp)) .data[[sp]] else NA_character_,
              tax_fam = if (!is.null(fam)) .data[[fam]] else NA_character_)
  message("  -> dynamique : ", sum(summary$N_dead), " morts (dont ", sum(summary$N_presumed_dead),
          " présumés morts) et ", sum(summary$N_recruits), " recrues sur ",
          nrow(summary), " intervalle(s)")
  list(summary = summary, dead_individuals = dead_individuals)
}

# Renvoie la première colonne existante parmi plusieurs noms possibles
pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) return(NULL)
  hit[1]
}

# Moyenne pondérée tolérante aux NA
wmean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

year_of <- function(x) suppressWarnings(as.integer(substr(as.character(x), 1, 4)))

## Dates des inventaires (une ligne par parcelle et par inventaire)
## À partir de census_features (year / month / day / typevalue) ; à défaut,
## à partir des colonnes first_census / last_census des métadonnées.
census_dates <- function(ext) {
  meta <- ext$dataset$metadata
  cf   <- ext$dataset$census_features
  num  <- function(x) suppressWarnings(as.integer(x))
  from_cf <- is.data.frame(cf) && nrow(cf) > 0 && any(c("year", "census_date") %in% names(cf))
  message("Chronologie : dates lues dans ",
          if (from_cf) "census_features (tous les inventaires)"
          else "les métadonnées (premier et dernier inventaire seulement) -> relancer extract_locality()")
  if (from_cf) {
    if ("type" %in% names(cf)) cf <- cf[cf$type == "census", , drop = FALSE]
    if (!"year" %in% names(cf)) {                       # format « censuses » : census_date "AAAA-MM"
      d <- as.character(cf$census_date)
      cf$year <- substr(d, 1, 4); cf$month <- substr(d, 6, 7); cf$day <- substr(d, 9, 10)
    }
    pid <- pick_col(cf, c("id_table_liste_plots", "id_liste_plots"))
    out <- tibble(
      id_liste_plots = if (!is.null(pid)) cf[[pid]]
                       else meta$id_liste_plots[match(cf$plot_name, meta$plot_name)],
      census = num(cf[["typevalue"]] %||% cf[["census_number"]] %||% NA),
      year  = num(cf$year),
      month = num(cf[["month"]] %||% NA),
      day   = num(cf[["day"]] %||% NA))
  } else {
    out <- bind_rows(
      tibble(id_liste_plots = meta$id_liste_plots, census = 1L,
             d = as.character(meta[["first_census"]] %||% NA)),
      tibble(id_liste_plots = meta$id_liste_plots, census = NA_integer_,
             d = as.character(meta[["last_census"]] %||% NA))) %>%
      mutate(year = num(substr(d, 1, 4)), month = num(substr(d, 6, 7)),
             day = num(substr(d, 9, 10))) %>%
      select(-d) %>% distinct(id_liste_plots, year, month, .keep_all = TRUE)
  }
  out %>%
    filter(!is.na(year), !is.na(id_liste_plots)) %>%
    mutate(month = ifelse(month %in% 1:12, month, NA_integer_),
           day = ifelse(day %in% 1:31, day, NA_integer_),
           precise = !is.na(month),
           date = as.Date(sprintf("%04d-%02d-%02d", year,
                                  ifelse(is.na(month), 7L, month),
                                  ifelse(is.na(day), 15L, day)))) %>%
    filter(!is.na(date)) %>%
    left_join(meta %>% select(id_liste_plots, plot_name, method), by = "id_liste_plots") %>%
    distinct(id_liste_plots, date, .keep_all = TRUE) %>%
    arrange(plot_name, date)
}

## ---- Statuts UICN (Liste rouge, via l'API publique de GBIF) ---------------
iucn_levels <- c("CR", "EN", "VU", "NT", "LC", "DD", "NE")
iucn_cols <- c(CR = "#D81E05", EN = "#FC7F3F", VU = "#E8C900", NT = "#CCE226",
               LC = "#60C659", DD = "#D1D1C6", NE = "#E6E6E6")

get_iucn_status <- function(species, cache_file, delay = 0.2, verbose = TRUE) {
  ## Catégorie Liste rouge UICN de chaque espèce, lue via l'API publique de GBIF
  ## (jeu de données « IUCN Red List of Threatened Species », sans clé).
  ## Résultats mis en cache (CSV) : seules les nouvelles espèces sont interrogées.
  if (!requireNamespace("jsonlite", quietly = TRUE))
    stop("Installer le package jsonlite : install.packages('jsonlite')")
  species <- sort(unique(na.omit(trimws(species))))
  species <- species[grepl("^[A-Z][a-z-]+ [a-z-]+$", species)]    # binômes stricts (pas de cf., aff., sp.)
  cache <- if (file.exists(cache_file) && file.size(cache_file) > 5) {
    utils::read.csv(cache_file, stringsAsFactors = FALSE, encoding = "UTF-8")
  } else data.frame(species = character(), iucn = character(),
                    gbif_key = integer(), date_query = character())
  todo <- setdiff(species, cache$species)

  if (length(todo) > 0) {
    gbif_get <- function(url) jsonlite::fromJSON(url, simplifyVector = TRUE)
    ## Une espèce -> list(code, key) ; erreur réseau -> erreur
    query_one <- function(sp) {
      m <- gbif_get(paste0("https://api.gbif.org/v1/species/match?rank=SPECIES&strict=true&name=",
                           utils::URLencode(sp, reserved = TRUE)))
      key <- m$speciesKey %||% m$usageKey
      if (is.null(key) || identical(m$matchType, "NONE"))
        return(list(code = "NE", key = NA_integer_))               # nom inconnu de GBIF
      r <- tryCatch(gbif_get(paste0("https://api.gbif.org/v1/species/", key, "/iucnRedListCategory")),
                    error = function(e) {                          # pas d'évaluation UICN -> NE
                      if (grepl("404|204|HTTP error 4|premature EOF|parse error",
                                conditionMessage(e))) list() else stop(e)
                    })
      list(code = as.character(r$code %||% "NE")[1], key = as.integer(key))
    }

    ## Test sur une espèce connue (Baillonella toxisperma = VU)
    test <- tryCatch(query_one("Baillonella toxisperma"), error = function(e) e)
    if (inherits(test, "error"))
      stop("Test GBIF en échec : ", conditionMessage(test),
           "\n -> vérifier la connexion internet (api.gbif.org).")
    if (verbose) message("Statuts UICN via GBIF - test : Baillonella toxisperma = ", test$code,
                         "\nInterrogation de ", length(todo), " espèce(s) (~",
                         ceiling(length(todo) * (delay + 0.5) / 60), " min)...")

    errs <- character()
    new <- lapply(seq_along(todo), function(i) {
      sp <- todo[i]
      res <- tryCatch(query_one(sp), error = function(e) e)
      Sys.sleep(delay)
      if (verbose && i %% 50 == 0) message("  ", i, "/", length(todo))
      if (inherits(res, "error")) {                                # NA : ré-interrogée au prochain lancement
        errs[sp] <<- conditionMessage(res)
        return(data.frame(species = sp, iucn = NA_character_, gbif_key = NA_integer_,
                          date_query = as.character(Sys.Date())))
      }
      data.frame(species = sp, iucn = res$code, gbif_key = res$key,
                 date_query = as.character(Sys.Date()))
    })
    new <- do.call(rbind, new)
    if (length(errs))
      message(length(errs), " requête(s) en erreur (ré-essayées au prochain lancement). Ex. : ",
              names(errs)[1], " -> ", errs[1])
    for (nm in setdiff(names(new), names(cache))) cache[[nm]] <- rep(NA, nrow(cache))  # ancien cache
    cache <- rbind(cache[, names(new)], new[!is.na(new$iucn), ])
    utils::write.csv(cache, cache_file, row.names = FALSE, fileEncoding = "UTF-8")
    if (verbose) message("Cache UICN : ", nrow(cache), " espèce(s) dans ", cache_file,
                         " (", sum(cache$iucn %in% c("CR", "EN", "VU")), " menacée(s))")
  }
  cache$iucn <- dplyr::recode(cache$iucn, "LR/lc" = "LC", "LR/nt" = "NT", "LR/cd" = "NT")
  cache[cache$species %in% species, c("species", "iucn")]
}

## ---- Annexes CITES (Species+, package rcites) -----------------------------
## spp_taxonconcept() plante à la mise en forme de la réponse : on lit la
## réponse brute (raw = TRUE). Une espèce absente de Species+ n'est pas inscrite.
get_cites_status <- function(species, cache_file, delay = 0.5, verbose = TRUE) {
  if (!requireNamespace("rcites", quietly = TRUE))
    stop("Installer le package rcites : install.packages('rcites')")
  if (!nzchar(Sys.getenv("SPECIESPLUS_TOKEN")))
    stop("Jeton Species+ absent : ajouter SPECIESPLUS_TOKEN=... dans .Renviron puis redémarrer R")
  species <- sort(unique(na.omit(trimws(species))))
  species <- species[grepl("^[A-Z][a-z-]+ [a-z-]+$", species)]
  cache <- if (file.exists(cache_file) && file.size(cache_file) > 5) {
    utils::read.csv(cache_file, stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = "NA")
  } else data.frame(species = character(), cites = character(),
                    annotation = character(), date_query = character())
  todo <- setdiff(species, cache$species)

  if (length(todo) > 0) {
    query_one <- function(sp) {
      res <- suppressMessages(rcites::spp_taxonconcept(query_taxon = sp, raw = TRUE))
      if (length(res) == 0) return(list(cites = "", annotation = ""))   # non inscrite
      hit <- Filter(function(x) identical(x$full_name, sp), res)
      x <- if (length(hit)) hit[[1]] else res[[1]]
      ann <- tryCatch(paste(unique(unlist(lapply(x$cites_listings, function(l)
                         l$annotation %||% l$hash_annotation))), collapse = " ; "),
                      error = function(e) "")
      list(cites = as.character(x$cites_listing %||% "")[1], annotation = ann %||% "")
    }
    test <- tryCatch(query_one("Pericopsis elata"), error = function(e) e)
    if (inherits(test, "error"))
      stop("Test Species+ en échec : ", conditionMessage(test))
    if (verbose) message("Annexes CITES via Species+ - test : Pericopsis elata = ", test$cites,
                         "\nInterrogation de ", length(todo), " espèce(s) (~",
                         ceiling(length(todo) * (delay + 0.7) / 60), " min)...")
    errs <- character()
    new <- lapply(seq_along(todo), function(i) {
      sp <- todo[i]
      res <- tryCatch(query_one(sp), error = function(e) e)
      Sys.sleep(delay)
      if (verbose && i %% 50 == 0) message("  ", i, "/", length(todo))
      if (inherits(res, "error")) {
        errs[sp] <<- conditionMessage(res)
        return(data.frame(species = sp, cites = NA_character_, annotation = NA_character_,
                          date_query = as.character(Sys.Date())))
      }
      data.frame(species = sp, cites = res$cites, annotation = res$annotation,
                 date_query = as.character(Sys.Date()))
    })
    new <- do.call(rbind, new)
    if (length(errs))
      message(length(errs), " requête(s) en erreur (ré-essayées au prochain lancement). Ex. : ",
              names(errs)[1], " -> ", errs[1])
    cache <- rbind(cache[, names(new)], new[!is.na(new$cites), ])
    utils::write.csv(cache, cache_file, row.names = FALSE, fileEncoding = "UTF-8")
    if (verbose) message("Cache CITES : ", nrow(cache), " espèce(s), ",
                         sum(nzchar(cache$cites) & cache$cites != "NC"), " inscrite(s)")
  }
  cache$cites[is.na(cache$cites)] <- ""
  cache[cache$species %in% species, c("species", "cites", "annotation")]
}

## ---- Carbone stocké (BIOMASS) ---------------------------------------------
## Adapté de pipeQha_NachtiMpem_v2.R (F. Mortier) : allométrie pantropicale de
## Chave et al. (2014) via BIOMASS::computeAGB(), densité du bois de la base
## (moyenne du taxon, à défaut moyenne du site), hauteur mesurée si elle existe,
## sinon prédite par un modèle hauteur-diamètre (Weibull) ajusté sur le site.
## Si trop peu de hauteurs sont mesurées, la hauteur est remplacée par le
## facteur environnemental E de Chave et al. (2014) (coordonnées du site).
compute_carbon <- function(trees, coord, carbon_fraction = 0.47, min_h = 30) {
  if (!requireNamespace("BIOMASS", quietly = TRUE))
    stop("Installer le package BIOMASS : install.packages('BIOMASS')")
  wd <- suppressWarnings(as.numeric(trees[[pick_col(trees, c("taxa_mean_wood_density", "wood_density")) %||% ".none"]] %||% NA))
  if (all(is.na(wd))) stop("densité du bois absente (taxa_mean_wood_density)")
  wd[is.na(wd)] <- mean(wd, na.rm = TRUE)
  h_col <- pick_col(trees, c("tree_height", "height"))
  h <- if (!is.null(h_col)) suppressWarnings(as.numeric(trees[[h_col]])) else rep(NA_real_, nrow(trees))
  h_ok <- is.finite(h) & h > 1.3
  d <- trees$.dbh
  if (sum(h_ok) >= min_h) {
    hd <- BIOMASS::modelHD(D = d[h_ok], H = h[h_ok], method = "weibull", useWeight = TRUE)
    h_pred <- BIOMASS::retrieveH(D = d, model = hd)$H
    h_use <- ifelse(h_ok, h, h_pred)
    agb <- BIOMASS::computeAGB(D = d, WD = wd, H = h_use)
    how <- paste0("hauteurs : ", sum(h_ok), " mesurées, modèle H-D pour les autres")
  } else {
    agb <- BIOMASS::computeAGB(D = d, WD = wd, coord = coord)
    how <- "hauteurs estimées par le facteur environnemental E (Chave et al. 2014)"
  }
  trees$.agb <- agb                                  # Mg de biomasse sèche par arbre
  list(agb_tree = agb, agb_total = sum(agb, na.rm = TRUE),
       c_total = carbon_fraction * sum(agb, na.rm = TRUE), method = how)
}

compute_fiche_stats <- function(ext, min_dbh_cm = 10, mou_date = as.Date("2023-07-10"),
                                use_carbon = TRUE, carbon_fraction = 0.47,
                                iucn = NULL, cites = NULL,
                                perm_method = "1ha-IRD",
                                pheno_method = "phenological_observatory") {

  meta <- ext$dataset$metadata
  ind  <- ext$dataset$individuals
  perm <- ext$permanent_plots

  dbh_col <- pick_col(ind, c("stem_diameter", "dbh"))
  sp_col  <- pick_col(ind, c("tax_sp_level", "species"))
  fam_col <- pick_col(ind, c("tax_fam", "family"))
  plot_id_col <- pick_col(ind, c("id_table_liste_plots_n", "id_liste_plots"))

  ind <- ind %>%
    mutate(.dbh = suppressWarnings(as.numeric(.data[[dbh_col]])),
           .sp  = .data[[sp_col]],
           .fam = .data[[fam_col]],
           .pid = .data[[plot_id_col]])

  ## Parcelles permanentes : arbres vivants au dernier inventaire, dbh >= seuil
  # (double contrôle id + nom : aucun arbre des observatoires phénologiques)
  trees <- ind %>%
    filter(.pid %in% perm$id_liste_plots,
           !"plot_name" %in% names(ind) | plot_name %in% perm$plot_name,
           !is.na(.dbh), .dbh >= min_dbh_cm)

  area_col <- pick_col(perm, c("plot_area", "area"))
  plot_area_ha <- if (!is.null(area_col)) {
    a <- suppressWarnings(as.numeric(perm[[area_col]]))
    ifelse(is.na(a), 1, a)
  } else rep(1, nrow(perm))
  # plot_area peut être en m² : on ramène en ha si nécessaire
  plot_area_ha <- ifelse(plot_area_ha > 100, plot_area_ha / 10000, plot_area_ha)
  area_tbl <- tibble(.pid = perm$id_liste_plots, area_ha = plot_area_ha)
  total_area <- sum(plot_area_ha)

  ## Inventaires (dates) par parcelle
  n_cens_col <- pick_col(perm, "n_census")
  census_tbl <- tibble(
    .pid = perm$id_liste_plots,
    plot_name = perm$plot_name,
    n_census = if (!is.null(n_cens_col)) as.integer(perm[[n_cens_col]]) else NA_integer_,
    first = year_of(perm[["first_census"]] %||% NA),
    last  = year_of(perm[["last_census"]] %||% NA)
  )

  ## Mortalité / recrutement / croissance (moyennes sur les intervalles)
  mort <- ext$mortality$summary
  grow <- ext$growths$summary

  mort_plot <- if (!is.null(mort)) mort %>%
    group_by(plot_name) %>%
    summarise(mort_pct = wmean(mortality_percent_yr, N_outset),
              recr_pct = wmean(recruitment_percent_yr, N_survivor),
              n_dead = sum(N_dead, na.rm = TRUE),
              .groups = "drop") else
    tibble(plot_name = character(), mort_pct = numeric(), recr_pct = numeric(), n_dead = integer())

  grow_plot <- if (!is.null(grow)) grow %>%
    group_by(plot_name) %>%
    summarise(growth_mm = wmean(mean_growth_mm_yr, n_valid), .groups = "drop") else
    tibble(plot_name = character(), growth_mm = numeric())

  ## Tableau par parcelle
  per_plot <- trees %>%
    group_by(.pid) %>%
    summarise(n_trees = n(),
              n_sp = n_distinct(.sp, na.rm = TRUE),
              ba = sum(pi * (.dbh / 200)^2),
              .groups = "drop") %>%
    right_join(census_tbl, by = ".pid") %>%
    left_join(area_tbl, by = ".pid") %>%
    mutate(n_trees_ha = n_trees / area_ha, ba_ha = ba / area_ha) %>%
    left_join(mort_plot, by = "plot_name") %>%
    left_join(grow_plot, by = "plot_name") %>%
    arrange(plot_name)

  ## Observatoire phénologique
  pheno_ids <- meta$id_liste_plots[meta$method == pheno_method]
  pheno <- ind %>% filter(.pid %in% pheno_ids)

  ## Chiffres clés
  years <- c(census_tbl$first, census_tbl$last)
  kpi <- list(
    n_plots      = nrow(perm),
    area_ha      = total_area,
    n_trees      = nrow(trees),
    n_species    = n_distinct(trees$.sp, na.rm = TRUE),
    n_families   = n_distinct(trees$.fam, na.rm = TRUE),
    pct_sp_ident = 100 * mean(!is.na(trees$.sp)),
    n_census_tot = sum(census_tbl$n_census, na.rm = TRUE),
    year_min     = suppressWarnings(min(years, na.rm = TRUE)),
    year_max     = suppressWarnings(max(years, na.rm = TRUE)),
    ba_ha        = sum(per_plot$ba, na.rm = TRUE) / total_area,
    trees_ha     = nrow(trees) / total_area,
    mort_pct     = if (!is.null(mort)) wmean(mort$mortality_percent_yr, mort$N_outset) else NA,
    recr_pct     = if (!is.null(mort)) wmean(mort$recruitment_percent_yr, mort$N_survivor) else NA,
    growth_mm    = if (!is.null(grow)) wmean(grow$mean_growth_mm_yr, grow$n_valid) else NA,
    n_pheno_ind  = nrow(pheno),
    n_pheno_sp   = n_distinct(pheno$.sp, na.rm = TRUE)
  )

  ## Espèces dominantes (abondance) et structure diamétrique
  # Espèces dominantes : classées par surface terrière (m²/ha), effectif conservé
  top_sp <- trees %>%
    filter(!is.na(.sp)) %>%
    group_by(.sp, .fam) %>%
    summarise(n = n(), ba = sum(pi * (.dbh / 200)^2), .groups = "drop") %>%
    mutate(ba_ha = ba / total_area,
           pct = 100 * n / nrow(trees),
           pct_ba = 100 * ba / sum(pi * (trees$.dbh / 200)^2)) %>%
    arrange(desc(ba)) %>%
    slice_head(n = 10)

  ## Statuts UICN : espèces en danger (CR, EN) présentes dans les parcelles
  threatened <- NULL
  if (!is.null(iucn) && nrow(iucn) > 0) {
    sp_tab <- trees %>% filter(!is.na(.sp)) %>% count(.sp, name = "n") %>%
      left_join(iucn, by = c(".sp" = "species")) %>%
      mutate(iucn = ifelse(is.na(iucn), "NE", iucn))
    threatened <- sp_tab %>% filter(iucn %in% c("CR", "EN")) %>%
      mutate(iucn = factor(iucn, levels = iucn_levels)) %>% arrange(iucn, desc(n))
    kpi$n_threat    <- nrow(threatened)
    kpi$n_nt        <- sum(sp_tab$iucn == "NT")
    kpi$n_assessed  <- sum(!sp_tab$iucn %in% c("NE", "DD"))
    top_sp <- top_sp %>% left_join(iucn, by = c(".sp" = "species")) %>%
      mutate(iucn = factor(ifelse(is.na(iucn), "NE", iucn), levels = iucn_levels))
  }

  ## Annexes CITES : espèces inscrites (I, II, III) présentes dans les parcelles
  cites_sp <- NULL
  if (!is.null(cites) && nrow(cites) > 0) {
    cites_sp <- trees %>% filter(!is.na(.sp)) %>% count(.sp, name = "n") %>%
      inner_join(cites, by = c(".sp" = "species")) %>%
      filter(cites %in% c("I", "II", "III", "I/II", "I/III", "II/III", "I/II/III")) %>%
      arrange(cites, desc(n))
    kpi$n_cites <- nrow(cites_sp)
  }

  breaks <- c(seq(10, 100, by = 10), Inf)
  labs_cl <- c(as.character(breaks[-c(length(breaks) - 1, length(breaks))]), "≥100")
  diam <- trees %>%
    mutate(cl = cut(.dbh, breaks = breaks, right = FALSE, labels = labs_cl)) %>%
    count(cl, .drop = FALSE) %>%
    mutate(n_ha = n / total_area)

  ## ---- Faits marquants ("Le saviez-vous ?") ----
  facts <- list()
  # L'arbre champion : le plus gros diamètre au dernier inventaire,
  # parcelles permanentes uniquement (pas les observatoires)
  h_col <- pick_col(trees, c("tree_height", "height"))
  champ <- trees %>% filter(plot_name %in% perm$plot_name) %>%
    arrange(desc(.dbh)) %>% slice_head(n = 1)
  if (nrow(champ) == 1) {
    h_champ <- if (!is.null(h_col)) suppressWarnings(as.numeric(champ[[h_col]])) else NA
    facts$champion <- list(sp = champ$.sp %||% NA, dbh = champ$.dbh,
                           plot = champ$plot_name, h = h_champ)
  }
  # La rareté : espèces représentées par un seul arbre
  sp_n <- trees %>% filter(!is.na(.sp)) %>% count(.sp)
  facts$rarity <- list(n_single = sum(sp_n$n == 1), n_sp = nrow(sp_n),
                       pct = 100 * mean(sp_n$n == 1))
  # Les disparus : arbres morts entre inventaires successifs
  dead <- ext$mortality$dead_individuals
  if (is.data.frame(dead)) dead <- dead %>% filter(plot_name %in% perm$plot_name)   # parcelles permanentes
  if (is.data.frame(dead) && nrow(dead) > 0) {
    sp_d <- pick_col(dead, c("tax_sp_level", "species"))
    big <- dead %>% arrange(desc(dbh_at_death_cm)) %>% slice_head(n = 1)
    facts$dead <- list(n = nrow(dead), n_plots = n_distinct(dead$plot_name),
                       big_sp = if (!is.null(sp_d)) big[[sp_d]] else NA,
                       big_dbh = big$dbh_at_death_cm, big_plot = big$plot_name)
  }
  # Le carbone stocké
  if (use_carbon) {
    coord <- c(mean(meta$ddlon, na.rm = TRUE), mean(meta$ddlat, na.rm = TRUE))
    cb <- tryCatch(compute_carbon(trees, coord, carbon_fraction),
                   error = function(e) { message("Carbone non calculé : ", conditionMessage(e)); NULL })
    if (!is.null(cb)) {
      trees$.agb <- cb$agb_tree
      per_plot <- per_plot %>% left_join(
        trees %>% group_by(.pid) %>% summarise(agb = sum(.agb, na.rm = TRUE), .groups = "drop"),
        by = ".pid") %>% mutate(agb_ha = agb / area_ha, c_ha = carbon_fraction * agb_ha)
      facts$carbon <- list(c_ha = cb$c_total / total_area, c_total = cb$c_total,
                           co2_total = cb$c_total * 44 / 12, area = total_area,
                           method = cb$method)
    }
  }

  cens <- census_dates(ext) %>% filter(method == perm_method)
  kpi$n_census_tot <- if (nrow(cens) > 0) nrow(cens) else kpi$n_census_tot
  if (nrow(cens) > 0) {
    kpi$year_min <- min(as.integer(format(cens$date, "%Y")))
    kpi$year_max <- max(as.integer(format(cens$date, "%Y")))
  }
  kpi$n_census_mou <- sum(cens$date >= mou_date)

  list(kpi = kpi, per_plot = per_plot, top_sp = top_sp, diam = diam,
       meta = meta, coords_sf = ext$dataset$coordinates_sf, census = cens,
       threatened = threatened, cites = cites_sp, facts = facts, all_plots = ext$all_plots)
}

`%||%` <- function(a, b) if (is.null(a)) b else a


## ---- 3. GRAPHIQUES ----------------------------------------------------------

theme_fiche <- function(base = 9) {
  theme_minimal(base_size = base) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          axis.title = element_text(colour = pal["grey"], size = base - 1),
          axis.text = element_text(colour = pal["ink"]),
          plot.title = element_text(face = "bold", colour = pal["forest"], size = base + 2),
          plot.subtitle = element_text(colour = pal["grey"], size = base - 1),
          plot.title.position = "plot",
          plot.margin = margin(4, 6, 4, 4))
}

## ---- Fonds de carte (tuiles web via maptiles) -------------------------------
## Les tuiles sont téléchargées une fois puis lues dans tiles_cache.
## Sans maptiles ou sans internet, la carte est produite sans fond (ou avec les
## frontières de rnaturalearth si ce package est installé).
tile_zoom <- function(xlim, ylim, max_zoom = 16) {
  span <- max(diff(xlim), diff(ylim), 1e-4)
  min(max_zoom, max(3, floor(log2(360 / span)) + 2))
}

get_basemap <- function(xlim, ylim, provider, zoom = tile_zoom(xlim, ylim),
                        cachedir = tiles_cache) {
  if (is.null(provider) || !requireNamespace("maptiles", quietly = TRUE) ||
      !requireNamespace("terra", quietly = TRUE)) {
    message("  fond de carte non disponible (installer maptiles et terra)")
    return(NULL)
  }
  dir.create(cachedir, showWarnings = FALSE, recursive = TRUE)
  bb <- sf::st_as_sfc(sf::st_bbox(c(xmin = xlim[1], ymin = ylim[1], xmax = xlim[2], ymax = ylim[2]),
                                  crs = sf::st_crs(4326)))
  r <- tryCatch(maptiles::get_tiles(bb, provider = provider, zoom = zoom, crop = TRUE,
                                    cachedir = cachedir, verbose = FALSE),
                error = function(e) { message("  tuiles ", provider, " : ", conditionMessage(e)); NULL })
  if (is.null(r)) return(NULL)
  r <- terra::project(r, "EPSG:4326", method = "bilinear")
  terra::crop(r, terra::ext(xlim[1], xlim[2], ylim[1], ylim[2]))
}

basemap_layer <- function(r) {
  if (is.null(r)) return(NULL)
  a <- terra::as.array(r[[1:min(3, terra::nlyr(r))]])
  if (dim(a)[3] == 1) a <- array(rep(a, 3), c(dim(a)[1:2], 3))
  a[is.na(a)] <- 255
  a <- pmin(pmax(a / 255, 0), 1)
  e <- as.vector(terra::ext(r))
  annotation_raster(a, xmin = e[[1]], xmax = e[[2]], ymin = e[[3]], ymax = e[[4]], interpolate = TRUE)
}

basemap_caption <- function(provider, r) {
  if (is.null(r)) return(NULL)
  if (grepl("^Esri", provider)) "Fond : Esri" else if (grepl("OpenStreetMap|OSM", provider))
    "Fond : © OpenStreetMap" else if (grepl("CartoDB", provider)) "Fond : © OSM, © CARTO" else NULL
}

## Emprise de la localité (parcelles + polygones), avec marge
locality_extent <- function(st, pad_frac = 0.15, min_span = 0.01) {
  pts <- st$meta %>% filter(!is.na(ddlon), !is.na(ddlat))
  bx <- range(pts$ddlon); by <- range(pts$ddlat)
  sfp <- st$coords_sf
  if (inherits(sfp, "sf") && nrow(sfp) > 0) {
    b <- sf::st_bbox(sfp); bx <- range(c(bx, b[c(1, 3)])); by <- range(c(by, b[c(2, 4)]))
  }
  cx <- mean(bx); cy <- mean(by)
  span <- max(diff(bx), diff(by), min_span) * (1 + 2 * pad_frac)
  list(x = cx + c(-1, 1) * span / 2, y = cy + c(-1, 1) * span / 2)
}

## Carte d'ensemble : toutes les parcelles du pays + encadré rouge sur la localité
plot_map_overview <- function(st, site_title, provider = basemap_overview) {
  zx <- locality_extent(st)
  ap <- st$all_plots
  if (is.null(ap) || nrow(ap) == 0) ap <- st$meta %>% filter(!is.na(ddlon), !is.na(ddlat))
  xr <- range(c(ap$ddlon, zx$x)); yr <- range(c(ap$ddlat, zx$y))
  pad <- max(diff(xr), diff(yr), 1) * 0.12
  xlim <- xr + c(-pad, pad); ylim <- yr + c(-pad, pad)
  # encadré : au moins 4 % de l'emprise pour rester visible
  half <- max(diff(zx$x), diff(xlim) * 0.04) / 2
  box <- data.frame(xmin = mean(zx$x) - half, xmax = mean(zx$x) + half,
                    ymin = mean(zx$y) - half, ymax = mean(zx$y) + half)
  r <- get_basemap(xlim, ylim, provider)
  g <- ggplot()
  if (!is.null(r)) {
    g <- g + basemap_layer(r)
  } else if (requireNamespace("rnaturalearth", quietly = TRUE)) {
    ctry <- tryCatch(rnaturalearth::ne_countries(scale = 50, continent = "Africa", returnclass = "sf"),
                     error = function(e) NULL)
    if (!is.null(ctry)) g <- g + geom_sf(data = ctry, fill = "#F4F1E8", colour = "grey55", linewidth = 0.25)
  }
  n_net <- nrow(ap)
  g + geom_point(data = ap, aes(ddlon, ddlat), shape = 21, size = 1.1, stroke = 0.25,
                 fill = "white", colour = pal[["forest"]], alpha = 0.9) +
    geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = NA, colour = "#D7191C", linewidth = 0.7) +
    annotate("label", x = box$xmax, y = box$ymax, label = site_title, hjust = 0, vjust = 0,
             size = 2.4, colour = "#D7191C", fill = scales::alpha("white", 0.8),
             label.size = 0, label.padding = unit(0.6, "mm"), fontface = "bold") +
    coord_sf(xlim = xlim, ylim = ylim, expand = FALSE, crs = 4326, default_crs = 4326) +
    scale_x_continuous(breaks = pretty(xlim, 3)) + scale_y_continuous(breaks = pretty(ylim, 4)) +
    labs(title = "Le réseau cafriPlot",
         subtitle = paste0(fmt(n_net), " parcelles au ", ifelse(overview_country == "Cameroon", "Cameroun", overview_country)),
         caption = basemap_caption(provider, r), x = NULL, y = NULL) +
    theme_fiche() +
    theme(panel.background = element_rect(fill = "#E8EEF2", colour = NA),
          panel.border = element_rect(fill = NA, colour = "grey70", linewidth = 0.3),
          plot.caption = element_text(size = 5, colour = pal[["grey"]]),
          axis.text = element_text(size = 5.5, colour = pal[["grey"]]))
}

## Zoom : parcelles de la localité sur image satellite
plot_map_zoom <- function(st, site_title, perm_method, pheno_method, provider = basemap_zoom) {
  zx <- locality_extent(st)
  meta <- st$meta
  lab_method <- c(setNames("Parcelle permanente (1 ha)", perm_method),
                  setNames("Observatoire phénologique", pheno_method))
  r <- get_basemap(zx$x, zx$y, provider)
  on_img <- !is.null(r)
  cols <- setNames(c(if (on_img) "#FFD23F" else pal[["leaf"]], if (on_img) "#FF7F11" else pal[["amber"]]),
                   lab_method)
  pts <- meta %>% filter(!is.na(ddlon), !is.na(ddlat)) %>% mutate(type = lab_method[method])
  g <- ggplot() + basemap_layer(r)
  sfp <- st$coords_sf
  has_sf <- inherits(sfp, "sf") && nrow(sfp) > 0
  if (has_sf) {
    sfp <- sfp %>% left_join(meta %>% select(id_liste_plots, method), by = "id_liste_plots") %>%
      mutate(type = lab_method[method])
    g <- g + geom_sf(data = sfp, aes(colour = type), fill = NA, linewidth = 0.5,
                     show.legend = FALSE)
  }
  lab_df <- pts %>% filter(method == perm_method) %>%
    mutate(lab = sub("^[A-Za-z_]+", "", plot_name))
  g <- g + geom_point(data = pts, aes(ddlon, ddlat, colour = type), size = if (has_sf) 0.7 else 2.2)
  g <- g + if (requireNamespace("ggrepel", quietly = TRUE))
    ggrepel::geom_text_repel(data = lab_df, aes(ddlon, ddlat, label = lab), size = 2.3,
                             colour = if (on_img) "white" else pal[["ink"]],
                             bg.color = if (on_img) "black" else "white", bg.r = 0.12,
                             min.segment.length = 0.2, segment.colour = "grey85",
                             segment.size = 0.2, max.overlaps = 30, seed = 1)
  else geom_text(data = lab_df, aes(ddlon, ddlat, label = lab), size = 2.3, vjust = -1,
                 colour = if (on_img) "white" else pal[["ink"]], check_overlap = TRUE)
  g + scale_colour_manual(values = cols, name = NULL) +
    coord_sf(xlim = zx$x, ylim = zx$y, expand = FALSE, crs = 4326, default_crs = 4326) +
    scale_x_continuous(breaks = pretty(zx$x, 2)) + scale_y_continuous(breaks = pretty(zx$y, 3)) +
    labs(title = paste0("Zoom sur ", site_title), subtitle = "Numéros des parcelles permanentes",
         caption = basemap_caption(provider, r), x = NULL, y = NULL) +
    theme_fiche() +
    theme(legend.position = "bottom", legend.margin = margin(0, 0, 0, 0),
          legend.text = element_text(size = 6.5), legend.key.size = unit(3, "mm"),
          panel.background = element_rect(fill = "#FAFBF9", colour = NA),
          panel.border = element_rect(fill = NA, colour = "#D7191C", linewidth = 0.8),
          plot.caption = element_text(size = 5, colour = pal[["grey"]]),
          axis.text = element_text(size = 5.5, colour = pal[["grey"]])) +
    guides(colour = guide_legend(nrow = 2, override.aes = list(size = 2)))
}

plot_diam <- function(st, min_dbh_cm) {
  ggplot(st$diam, aes(cl, n_ha)) +
    geom_col(fill = pal[["leaf"]], width = 0.8) +
    geom_text(aes(label = format(round(n_ha), big.mark = " ")),
              vjust = -0.4, size = 2.4, colour = pal[["ink"]]) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "Structure diamétrique",
         subtitle = paste0("Arbres vivants par hectare, dernier inventaire (dbh ≥ ", min_dbh_cm, " cm)"),
         x = "Classe de diamètre (cm, borne inférieure, classes de 10 cm)", y = NULL) +
    theme_fiche() +
    theme(axis.text.y = element_blank(),
          panel.grid.major = element_blank(),
          axis.text.x = element_text(size = 6.5))
}

plot_timeline <- function(st, mou_date = NULL) {
  d <- st$census
  if (is.null(d) || nrow(d) == 0) return(ggplot() + theme_void() +
                                           labs(title = "Chronologie des inventaires : dates non disponibles"))
  ord <- d %>% group_by(plot_name) %>% summarise(first = min(date), .groups = "drop") %>%
    arrange(desc(first), desc(plot_name))
  d <- d %>% mutate(plot_name = factor(plot_name, levels = ord$plot_name))
  seg <- d %>% group_by(plot_name) %>% summarise(x0 = min(date), x1 = max(date), .groups = "drop")
  xr <- range(d$date)
  ggplot() +
    geom_segment(data = seg, aes(x = x0, xend = x1, y = plot_name, yend = plot_name),
                 colour = "grey75", linewidth = 0.6) +
    geom_point(data = d, aes(date, plot_name), shape = 21, size = 2.6,
               fill = pal[["leaf"]], colour = "white", stroke = 0.4) +
    scale_x_date(date_labels = "%Y", date_breaks = if (diff(xr) > 3650) "2 years" else "1 year",
                 expand = expansion(mult = c(0.04, 0.06))) +
    labs(title = "Chronologie des inventaires",
         subtitle = "Un point = un inventaire complet d'une parcelle",
         x = NULL, y = NULL) +
    theme_fiche() +
    theme(panel.grid.major.x = element_line(colour = "grey92", linewidth = 0.2),
          axis.text.y = element_text(size = 6.5),
          axis.text.x = element_text(size = 7))
}

plot_species <- function(st) {
  d <- st$top_sp %>% mutate(.sp = factor(.sp, levels = rev(.sp)))
  ggplot(d, aes(ba_ha, .sp)) +
    geom_col(fill = pal[["leaf"]], width = 0.75) +
    geom_text(aes(label = format(round(ba_ha, 2), decimal.mark = ",")),
              hjust = -0.15, size = 2.3, colour = pal[["ink"]]) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.3))) +
    labs(title = "Espèces dominantes",
         subtitle = "Surface terrière (m²/ha), parcelles permanentes",
         x = NULL, y = NULL) +
    theme_fiche() +
    theme(axis.text.y = element_text(face = "italic", size = 6.8),
          axis.text.x = element_blank(),
          panel.grid.major = element_blank(),
          legend.position = "none")
}


## ---- 4. MISE EN PAGE (A4 paysage) -------------------------------------------

fmt <- function(x, digits = 0) {
  if (length(x) == 0 || is.na(x) || !is.finite(x)) return("–")
  formatC(round(x, digits), format = "f", digits = digits,
          big.mark = " ", decimal.mark = ",")
}

draw_logo <- function(file, x, y, h) {
  if (!file.exists(file)) return(invisible())
  img <- png::readPNG(file)
  asp <- dim(img)[2] / dim(img)[1]
  grid.raster(img, x = x, y = y, height = unit(h, "mm"),
              width = unit(h * asp, "mm"), just = c("right", "centre"))
  invisible(h * asp)
}

## QR code : matrice logique (TRUE = module noir), marge blanche comprise
make_qr <- function(url) {
  if (!requireNamespace("qrcode", quietly = TRUE)) {
    message("  QR codes non produits : install.packages('qrcode')"); return(NULL)
  }
  m <- unclass(qrcode::qr_code(url, ecl = "M"))
  m <- matrix(as.logical(m), nrow = nrow(m))
  q <- matrix(FALSE, nrow(m) + 4, ncol(m) + 4); q[3:(nrow(m) + 2), 3:(ncol(m) + 2)] <- m
  q
}

## Bandeau « Pour en savoir plus » : un QR code + l'adresse pour chaque lien
draw_qr_strip <- function(links) {
  qrs <- lapply(links, make_qr)
  if (all(vapply(qrs, is.null, logical(1)))) return(invisible(NULL))
  grid.roundrect(gp = gpar(fill = "white", col = pal[["moss"]], lwd = 0.8), r = unit(2, "mm"))
  h_mm <- convertHeight(unit(1, "npc"), "mm", valueOnly = TRUE)
  qs <- h_mm - 4                                   # côté du QR code (mm)
  n <- length(links)
  for (j in seq_len(n)) {
    pushViewport(viewport(x = (j - 1) / n, width = 1 / n, just = "left"))
    if (!is.null(qrs[[j]])) {
      img <- ifelse(qrs[[j]], "black", "white")
      grid.raster(img, x = unit(2, "mm"), y = unit(0.5, "npc"), width = unit(qs, "mm"),
                  height = unit(qs, "mm"), just = "left", interpolate = FALSE)
    }
    grid.text(if (j == 1) "Pour en savoir plus" else "", x = unit(qs + 4, "mm"),
              y = unit(1, "npc") - unit(3, "mm"), just = c("left", "top"),
              gp = gpar(fontsize = 6.5, col = pal[["grey"]]))
    grid.text(names(links)[j], x = unit(qs + 4, "mm"), y = unit(0.45, "npc"), just = "left",
              gp = gpar(fontsize = 8.5, fontface = "bold", col = pal[["forest"]]))
    popViewport()
  }
}

kpi_tile <- function(value, label, note = NULL, col = pal[["forest"]]) {
  grid.roundrect(gp = gpar(fill = pal[["mist"]], col = NA), r = unit(2, "mm"))
  grid.text(value, x = unit(4, "mm"), y = unit(1, "npc") - unit(7.5, "mm"),
            just = "left", gp = gpar(fontsize = 19, fontface = "bold", col = col))
  grid.text(label, x = unit(4, "mm"), y = unit(1, "npc") - unit(13.5, "mm"),
            just = c("left", "top"), gp = gpar(fontsize = 7.8, col = pal[["ink"]], lineheight = 0.95))
  if (!is.null(note))
    grid.text(note, x = unit(4, "mm"), y = unit(2, "mm"),
              just = c("left", "bottom"), gp = gpar(fontsize = 6.5, col = pal[["grey"]]))
}

fact_card <- function(head, title, body, col = pal[["forest"]]) {
  grid.roundrect(gp = gpar(fill = "white", col = pal[["moss"]], lwd = 0.8), r = unit(2, "mm"))
  grid.text(head, x = unit(3, "mm"), y = unit(1, "npc") - unit(3, "mm"), just = c("left", "top"),
            gp = gpar(fontsize = 7, fontface = "bold", col = col))
  grid.text(title, x = unit(3, "mm"), y = unit(1, "npc") - unit(7.5, "mm"), just = c("left", "top"),
            gp = gpar(fontsize = 11, fontface = "bold", col = pal[["ink"]]))
  grid.text(body, x = unit(3, "mm"), y = unit(1, "npc") - unit(13, "mm"), just = c("left", "top"),
            gp = gpar(fontsize = 6.8, col = pal[["ink"]], lineheight = 1.05))
}

wrap <- function(x, width = 33) paste(strwrap(x, width = width), collapse = "\n")

draw_facts <- function(f) {
  cards <- list()
  if (!is.null(f$champion)) {
    c1 <- f$champion
    cards[[length(cards) + 1]] <- list("L'ARBRE CHAMPION",
      paste0(fmt(c1$dbh), " cm de diamètre"),
      wrap(paste0("Le plus gros arbre suivi est un ", if (is.na(c1$sp)) "arbre non identifié" else c1$sp,
                  " (parcelle ", c1$plot, ")",
                  if (is.finite(c1$h)) paste0(", haut de ", fmt(c1$h), " m") else "", ".")))
  }
  if (!is.null(f$rarity) && f$rarity$n_sp > 0) {
    r <- f$rarity
    cards[[length(cards) + 1]] <- list("LA RARETÉ",
      paste0(fmt(r$pct), " % des espèces"),
      wrap(paste0(fmt(r$n_single), " espèces sur ", fmt(r$n_sp),
                  " ne sont représentées que par un seul arbre : un hectare ne suffit pas à tout voir !")))
  }
  if (!is.null(f$dead)) {
    d <- f$dead
    cards[[length(cards) + 1]] <- list("LES DISPARUS",
      paste0(fmt(d$n), " arbres morts"),
      wrap(paste0("entre deux inventaires. Le plus gros : un ",
                  if (is.na(d$big_sp)) "arbre non identifié" else d$big_sp,
                  " de ", fmt(d$big_dbh), " cm (", d$big_plot, ").")))
  }
  if (!is.null(f$carbon)) {
    cb <- f$carbon
    cards[[length(cards) + 1]] <- list("LE CARBONE STOCKÉ",
      paste0(fmt(cb$c_ha), " t de carbone/ha"),
      wrap(paste0("soit ", fmt(cb$co2_total), " t de CO₂ retirées de l'atmosphère et stockées ",
                  "dans les arbres des ", fmt(cb$area), " ha suivis.")))
  }
  grid.text("Le saviez-vous ?", x = 0, y = unit(1, "npc") - unit(2, "mm"), just = c("left", "top"),
            gp = gpar(fontsize = 11, fontface = "bold", col = pal[["forest"]]))
  n <- length(cards); if (n == 0) return(invisible())
  gap <- 3; top <- 9
  W <- convertWidth(unit(1, "npc"), "mm", valueOnly = TRUE)
  H <- convertHeight(unit(1, "npc"), "mm", valueOnly = TRUE) - top
  cw <- (W - gap) / 2; ch <- (H - gap) / 2
  for (i in seq_len(n)) {
    cc <- (i - 1) %% 2; rr <- (i - 1) %/% 2
    pushViewport(viewport(x = unit(cc * (cw + gap), "mm"), y = unit(H - rr * (ch + gap), "mm"),
                          width = unit(cw, "mm"), height = unit(ch, "mm"), just = c("left", "top")))
    fact_card(cards[[i]][[1]], cards[[i]][[2]], cards[[i]][[3]],
              col = c(pal[["leaf"]], pal[["amber"]], pal[["grey"]], pal[["forest"]])[i])
    popViewport()
  }
}

draw_fiche <- function(st, file, site_title, site_sub, logo_files,
                       perm_method, pheno_method, min_dbh_cm,
                       mou_date = as.Date("2023-07-10"), bottom_left_panel = "timeline",
                       date_label = format(Sys.Date(), "%B %Y")) {

  k <- st$kpi
  dev <- tryCatch({ cairo_pdf(file, width = 297 / 25.4, height = 210 / 25.4, onefile = TRUE); "cairo" },
                  error = function(e) { pdf(file, width = 297 / 25.4, height = 210 / 25.4,
                                            encoding = "ISOLatin1"); "pdf" })
  on.exit(dev.off(), add = TRUE)
  grid.newpage()
  m <- 10   # marge (mm)

  ## En-tête
  pushViewport(viewport(x = unit(m, "mm"), y = unit(1, "npc") - unit(m, "mm"),
                        width = unit(297 - 2 * m, "mm"), height = unit(22, "mm"),
                        just = c("left", "top")))
  grid.text(site_title, x = 0, y = unit(1, "npc") - unit(1, "mm"), just = c("left", "top"),
            gp = gpar(fontsize = 24, fontface = "bold", col = pal[["forest"]]))
  grid.text(paste0(site_sub, "\nSynthèse des données cafriPlot  ·  ", date_label),
            x = 0, y = unit(2.5, "mm"), just = c("left", "bottom"),
            gp = gpar(fontsize = 9.5, col = pal[["grey"]], lineheight = 1.15))
  xr <- unit(1, "npc")
  for (f in rev(logo_files)) {
    if (!file.exists(f)) next
    img <- png::readPNG(f); asp <- dim(img)[2] / dim(img)[1]
    h <- if (asp < 1.3) 16 else 11
    grid.raster(img, x = xr, y = unit(0.55, "npc"), height = unit(h, "mm"),
                width = unit(h * asp, "mm"), just = c("right", "centre"))
    xr <- xr - unit(h * asp + 5, "mm")
  }
  grid.lines(x = c(0, 1), y = unit(0, "mm"), gp = gpar(col = pal[["moss"]], lwd = 0.8))
  popViewport()

  body_top <- 210 - m - 22 - 5      # mm depuis le bas
  body_h   <- body_top - m - 8      # laisse 8 mm pour le pied de page
  col_w    <- (297 - 2 * m - 2 * 6) / 3

  ## Colonne 1 : chiffres clés (2 x 4)
  tiles <- list(
    list(fmt(k$n_plots), "parcelles permanentes", paste0(fmt(k$area_ha, 0), " ha inventoriés")),
    list(fmt(k$n_trees), paste0("arbres vivants\n(dbh ≥ ", min_dbh_cm, " cm)"),
         paste0(fmt(k$trees_ha), " arbres/ha")),
    list(fmt(k$n_species), "espèces identifiées",
         if (!is.null(k$n_threat))
           paste0(fmt(k$n_families), " familles\n", fmt(k$n_threat), " en danger (UICN)",
                  if (!is.null(k$n_cites)) paste0(" · ", fmt(k$n_cites), " CITES") else "")
         else paste0(fmt(k$n_families), " familles · ", fmt(k$pct_sp_ident), " % identifiés")),
    list(fmt(k$ba_ha, 1), "surface terrière\n(m²/ha)", NULL),
    list(fmt(k$n_census_tot), "inventaires de parcelles",
         if (is.finite(k$year_min)) paste0(k$year_min, "–", k$year_max, " · ", fmt(k$n_census_mou), " depuis le MoU") else NULL),
    list(paste0(fmt(k$mort_pct, 1), " %"), "mortalité annuelle\nmoyenne",
         paste0("recrutement : ", fmt(k$recr_pct, 1), " %/an")),
    list(fmt(k$growth_mm, 1), "croissance diamétrique\n(mm/an)", NULL),
    list(fmt(k$n_pheno_ind), "arbres suivis sur\nl'observatoire phénologique",
         if (k$n_pheno_ind > 0) paste0(fmt(k$n_pheno_sp), " espèces") else NULL)
  )
  tile_w <- (col_w - 4) / 2
  qr_h   <- if (length(qr_links)) 22 else 0     # bandeau QR codes sous les tuiles
  tile_h <- (body_h - qr_h - (if (qr_h > 0) 4 else 0) - 3 * 4) / 4
  for (i in seq_along(tiles)) {
    cc <- (i - 1) %% 2; rr <- (i - 1) %/% 2
    pushViewport(viewport(x = unit(m + cc * (tile_w + 4), "mm"),
                          y = unit(body_top - rr * (tile_h + 4), "mm"),
                          width = unit(tile_w, "mm"), height = unit(tile_h, "mm"),
                          just = c("left", "top")))
    t <- tiles[[i]]
    kpi_tile(t[[1]], t[[2]], t[[3]],
             col = if (i %in% c(6, 7, 8)) pal[["amber"]] else pal[["forest"]])
    popViewport()
  }
  if (qr_h > 0) {
    pushViewport(viewport(x = unit(m, "mm"), y = unit(body_top - body_h, "mm"),
                          width = unit(col_w, "mm"), height = unit(qr_h, "mm"),
                          just = c("left", "bottom")))
    draw_qr_strip(qr_links)
    popViewport()
  }

  ## Zone droite (colonnes 2-3) : carte + espèces en haut, structure + tableau en bas
  x2 <- m + col_w + 6
  right_w <- 297 - m - x2
  vp_plot <- function(g, x, ytop, w, h) {
    pushViewport(viewport(x = unit(x, "mm"), y = unit(ytop, "mm"),
                          width = unit(w, "mm"), height = unit(h, "mm"),
                          just = c("left", "top")))
    print(g, newpage = FALSE)
    popViewport()
  }
  top_h <- body_h * 0.55
  bot_top <- body_top - top_h - 3
  bot_h <- body_h - top_h - 3
  map_w <- right_w * 0.60                     # deux cartes côte à côte
  ov_w  <- (map_w - 3) / 2
  vp_plot(plot_map_overview(st, site_title), x2, body_top, ov_w, top_h)
  vp_plot(plot_map_zoom(st, site_title, perm_method, pheno_method), x2 + ov_w + 3, body_top, ov_w, top_h)
  vp_plot(plot_species(st), x2 + map_w + 5, body_top, right_w - map_w - 5, top_h)

  diam_w <- right_w * 0.47
  vp_plot(if (identical(bottom_left_panel, "diam")) plot_diam(st, min_dbh_cm)
          else plot_timeline(st, mou_date), x2, bot_top, diam_w, bot_h)
  pushViewport(viewport(x = unit(x2 + diam_w + 6, "mm"), y = unit(bot_top, "mm"),
                        width = unit(right_w - diam_w - 6, "mm"), height = unit(bot_h, "mm"),
                        just = c("left", "top")))
  draw_facts(st$facts)
  popViewport()

  ## Espèces en danger (UICN EN, CR) : liste en bas de page
  if (!is.null(st$threatened) && nrow(st$threatened) > 0) {
    thr <- st$threatened
    shown <- head(thr, 6)
    txt <- paste0(shown$.sp, " (", shown$iucn, ")", collapse = " · ")
    if (nrow(thr) > 6) txt <- paste0(txt, " · + ", nrow(thr) - 6, " autre(s)")
    grid.text(paste0("Espèces en danger (Liste rouge UICN, EN et CR) : ", txt),
              x = unit(x2, "mm"), y = unit(m + 5, "mm"), just = c("left", "bottom"),
              gp = gpar(fontsize = 6.5, col = pal[["ink"]], fontface = "italic"))
  }
  if (!is.null(st$cites) && nrow(st$cites) > 0) {
    ci <- st$cites
    shown <- head(ci, 6)
    txt <- paste0(shown$.sp, " (annexe ", shown$cites, ")", collapse = " · ")
    if (nrow(ci) > 6) txt <- paste0(txt, " · + ", nrow(ci) - 6, " autre(s)")
    grid.text(paste0("Espèces inscrites à la CITES : ", txt),
              x = unit(x2, "mm"), y = unit(m + 1.8, "mm"), just = c("left", "bottom"),
              gp = gpar(fontsize = 6.5, col = pal[["ink"]], fontface = "italic"))
  }

  ## Pied de page
  grid.text(paste0("Source : base de données cafriPlot (IRD – Université de Yaoundé I), extraction du ",
                   format(Sys.Date(), "%d/%m/%Y"), ". Arbres vivants de dbh ≥ ", min_dbh_cm,
                   " cm au dernier inventaire ; mortalité, recrutement et croissance : moyennes des intervalles ",
                   "entre inventaires successifs.",
                   if (!is.null(st$facts$carbon))
                     "\nCarbone : biomasse aérienne (Chave et al. 2014, package BIOMASS) × 0,47 ; CO₂ = carbone × 44/12.",
                   " Les données sont la propriété de l'État du Cameroun et ",
                   "disponibles sur simple requête (cafriplot@ird.fr)."),
            x = unit(m, "mm"), y = unit(m - 5.5, "mm"), just = c("left", "bottom"),
            gp = gpar(fontsize = 6.2, col = pal[["grey"]], lineheight = 1.1))

  invisible(file)
}


## ---- 5. EXÉCUTION -----------------------------------------------------------

if (!exists(".fiche_no_run")) {
  ext <- extract_locality(locality, methods, perm_method)
  iucn <- if (use_iucn) tryCatch(
    get_iucn_status(ext$dataset$individuals$tax_sp_level, iucn_cache),
    error = function(e) { message("Statuts UICN non récupérés : ", conditionMessage(e)); NULL })
  cites <- if (use_cites) tryCatch(
    get_cites_status(ext$dataset$individuals$tax_sp_level, cites_cache),
    error = function(e) { message("Annexes CITES non récupérées : ", conditionMessage(e)); NULL })
  st  <- compute_fiche_stats(ext, min_dbh_cm = min_dbh_cm, mou_date = mou_date,
                             iucn = iucn, cites = cites,
                             perm_method = perm_method, pheno_method = pheno_method)
  draw_fiche(st, out_pdf, site_title, site_sub, logo_files,
             perm_method, pheno_method, min_dbh_cm,
             mou_date = mou_date, bottom_left_panel = bottom_left_panel)
  message("Fiche enregistrée : ", out_pdf)
}
