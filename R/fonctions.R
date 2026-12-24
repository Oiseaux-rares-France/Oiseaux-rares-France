# Fonctions utilisées par index.Rmd

DEPARTEMENTS <- c(
  "FR-PAC-04" = "Alpes-de-Haute-Provence", "FR-PAC-05" = "Hautes-Alpes",
  "FR-PAC-06" = "Alpes-Maritimes",         "FR-PAC-13" = "Bouches-du-Rhône",
  "FR-PAC-83" = "Var",                     "FR-PAC-84" = "Vaucluse"
)

# Du plus rare au plus commun. "à classer" = absent de statuts_paca.csv
COULEURS <- c(
  "exceptionnel" = "#7A2A8C", "très rare" = "#C62839", "à classer" = "#2A74B0",
  "rare" = "#E8772E", "peu commun" = "#E3B93C", "commun" = "#8D9A93"
)

# Mois pendant lesquels la colonne statut_hiver s'applique
MOIS_HIVER <- c("12", "01", "02")

# --- Lecture du tableau des statuts -----------------------------------------
lire_statuts <- function(fichier) {
  st <- read.csv2(fichier, fileEncoding = "UTF-8-BOM", na.strings = "",
                  strip.white = TRUE)
  valides <- setdiff(names(COULEURS), "à classer")
  faux <- setdiff(na.omit(c(st$statut, st$statut_hiver)), valides)
  if (length(faux)) stop("Statut inconnu dans le tableau : ", paste(faux, collapse = ", "))
  if (anyNA(st$statut)) stop("Statut vide pour : ", paste(st$nom_fr[is.na(st$statut)], collapse = ", "))
  # "Ardea ibis|Bubulcus ibis" -> une ligne par nom scientifique
  noms <- strsplit(st$nom_sci, "|", fixed = TRUE)
  st <- st[rep(seq_len(nrow(st)), lengths(noms)), ]
  st$espece <- vapply(noms, `[`, "", 1)[match(st$nom_sci, unique(st$nom_sci))]
  st$cle <- trimws(unlist(noms))
  doublons <- unique(st$cle[duplicated(st$cle)])
  if (length(doublons)) stop("Espèce en double : ", paste(doublons, collapse = ", "))
  st[c("cle", "espece", "nom_fr", "statut", "statut_hiver", "sensible")]
}

# --- Clé eBird : cle_ebird.txt, sinon .Renviron du projet, sinon variable EBIRD_KEY
trouver_cle <- function(dossier = ".") {
  nettoyer <- function(x) gsub("[^A-Za-z0-9]", "", sub("^\\s*EBIRD_KEY\\s*=", "", x))
  lire <- function(f) sub("^\ufeff", "", readLines(f, warn = FALSE, encoding = "UTF-8"))
  for (f in file.path(dossier, c("cle_ebird.txt", "cle_ebird.txt.txt"))) if (file.exists(f)) {
    cle <- nettoyer(lire(f))
    cle <- cle[cle != "" & cle != "COLLETACLEICI"]
    if (length(cle)) return(cle[1])
  }
  for (f in file.path(dossier, c(".Renviron", ".Renviron.txt"))) if (file.exists(f)) {
    cle <- nettoyer(grep("^\\s*EBIRD_KEY\\s*=", lire(f), value = TRUE))
    cle <- cle[cle != ""]
    if (length(cle)) return(cle[1])
  }
  cle <- nettoyer(Sys.getenv("EBIRD_KEY"))
  if (cle != "") return(cle)
  stop("Aucune clé eBird. Colle ta clé dans le fichier cle_ebird.txt du dossier :\n  ",
       normalizePath(dossier), call. = FALSE)
}

# --- Appel à eBird -----------------------------------------------------------
lire_ebird <- function(cle_api, jours,
                       base = Sys.getenv("EBIRD_URL", "https://api.ebird.org/v2")) {
  un_dep <- function(code) {
    rep <- httr2::request(base) |>
      httr2::req_url_path_append("data", "obs", code, "recent") |>
      httr2::req_url_query(back = jours, includeProvisional = "true", sppLocale = "fr") |>
      httr2::req_headers_redacted("X-eBirdApiToken" = cle_api) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_timeout(60) |>
      httr2::req_error(body = \(r) if (httr2::resp_status(r) == 403)
        "eBird refuse la clé : recopie-la depuis https://ebird.org/api/keygen") |>
      httr2::req_perform()
    d <- jsonlite::fromJSON(httr2::resp_body_string(rep))
    if (!is.data.frame(d) || !nrow(d)) return(NULL)
    for (col in c("howMany", "exoticCategory", "subId")) if (is.null(d[[col]])) d[[col]] <- NA
    d$departement <- unname(DEPARTEMENTS[code])
    d[c("sciName", "comName", "locName", "obsDt", "howMany", "lat", "lng",
        "obsValid", "locationPrivate", "subId", "exoticCategory", "departement")]
  }
  obs <- dplyr::bind_rows(lapply(names(DEPARTEMENTS), un_dep))
  # On s'arrête plutôt que de publier une page vide : l'ancienne reste en ligne
  if (!nrow(obs)) stop("eBird n'a renvoyé aucune observation.")
  obs
}

# --- Mise en forme : une ligne par espèce, la plus récente ---------------------
# vue = "generale" : statut de base, toutes les espèces
# vue = "hiver"    : seulement les espèces plus rares en hiver que le reste de l'année
preparer <- function(obs, statuts, masquer_sites_prives = TRUE, vue = "generale") {
  obs <- obs |>
    # on écarte les taxons indéterminés (sp., A/B), les hybrides et les échappés
    dplyr::filter(!grepl("/| sp\\.| x ", sub(" \\(.*", "", sub("^(\\S+ [a-z-]+) .*/.*", "\\1", sciName))),
                  is.na(exoticCategory) | exoticCategory != "X") |>
    dplyr::mutate(cle = sub("^(\\S+ [a-z-]+).*", "\\1", sciName),
                  date = as.Date(substr(obsDt, 1, 10))) |>
    dplyr::left_join(statuts, by = "cle") |>
    dplyr::mutate(
      espece = dplyr::coalesce(espece, cle),
      nom    = dplyr::coalesce(nom_fr, comName),
      hiver  = format(date, "%m") %in% MOIS_HIVER,
      statut = dplyr::coalesce(statut, "à classer"),
      sensible = !is.na(sensible) & sensible == "oui") |>
    dplyr::arrange(dplyr::desc(obsDt))

  if (vue == "hiver")
    obs <- obs |>
      dplyr::filter(hiver, statut_hiver %in% c("exceptionnel", "très rare", "rare"),
                    match(statut_hiver, names(COULEURS)) < match(statut, names(COULEURS))) |>
      dplyr::mutate(statut = statut_hiver)

  ailleurs <- obs |>
    dplyr::distinct(espece, departement) |>
    dplyr::summarise(departements = paste(sort(departement), collapse = ", "), .by = espece)

  obs <- obs |>
    dplyr::distinct(espece, .keep_all = TRUE) |>
    dplyr::left_join(ailleurs, by = "espece") |>
    dplyr::mutate(
      flou = masquer_sites_prives & locationPrivate & !sensible,
      lieu = dplyr::case_when(sensible ~ "Lieu masqué (espèce sensible)",
                              flou ~ "Site personnel (position arrondie)",
                              TRUE ~ locName),
      # ces valeurs sont effacées ICI : elles n'arrivent jamais dans la page
      lat = dplyr::case_when(sensible ~ NA, flou ~ round(lat, 2), TRUE ~ lat),
      lng = dplyr::case_when(sensible ~ NA, flou ~ round(lng, 2), TRUE ~ lng),
      subId = ifelse(sensible | !grepl("^S[0-9]+$", subId), NA, subId),
      rang = match(statut, names(COULEURS)),
      jour = format(date, "%d/%m/%Y")) |>
    dplyr::arrange(rang, dplyr::desc(obsDt))

  # Plusieurs espèces au même endroit : on écarte légèrement les points,
  # la plus rare restant au centre
  obs |>
    dplyr::mutate(k = dplyr::row_number() - 1, .by = c(lat, lng)) |>
    dplyr::mutate(lat_carte = lat + 0.0022 * sqrt(k) * sin(k * 2.4),
                  lng_carte = lng + 0.0030 * sqrt(k) * cos(k * 2.4)) |>
    dplyr::select(nom, sci = espece, statut, rang, date, jour, howMany, lieu, departement,
                  departements, obsValid, subId, lat_carte, lng_carte)
}

lien_liste <- function(id) ifelse(is.na(id), "",
  sprintf('<a href="https://ebird.org/checklist/%s" target="_blank" rel="noopener">Voir sur eBird</a>', id))
