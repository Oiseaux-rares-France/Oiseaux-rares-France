# Fonctions utilisées par index.Rmd

# --- Les régions du portail ---------------------------------------------------
# Une région est active dès que data/statuts_<id>.csv existe.
# "ebird" : code de la région sur eBird. À vérifier avant d'activer une région, en
# ouvrant https://ebird.org/region/<code> (surtout la Corse : FR-COR ou FR-20R).
REGIONS <- read.csv2(text = "id;nom;dans;ebird;departements
auvergne-rhone-alpes;Auvergne-Rhône-Alpes;en Auvergne-Rhône-Alpes;FR-ARA;01 03 07 15 26 38 42 43 63 69 73 74
bourgogne-franche-comte;Bourgogne-Franche-Comté;en Bourgogne-Franche-Comté;FR-BFC;21 25 39 58 70 71 89 90
bretagne;Bretagne;en Bretagne;FR-BRE;22 29 35 56
centre-val-de-loire;Centre-Val de Loire;en Centre-Val de Loire;FR-CVL;18 28 36 37 41 45
corse;Corse;en Corse;FR-COR;2A 2B
grand-est;Grand Est;dans le Grand Est;FR-GES;08 10 51 52 54 55 57 67 68 88
hauts-de-france;Hauts-de-France;dans les Hauts-de-France;FR-HDF;02 59 60 62 80
ile-de-france;Île-de-France;en Île-de-France;FR-IDF;75 77 78 91 92 93 94 95
normandie;Normandie;en Normandie;FR-NOR;14 27 50 61 76
nouvelle-aquitaine;Nouvelle-Aquitaine;en Nouvelle-Aquitaine;FR-NAQ;16 17 19 23 24 33 40 47 64 79 86 87
occitanie;Occitanie;en Occitanie;FR-OCC;09 11 12 30 31 32 34 46 48 65 66 81 82
pays-de-la-loire;Pays de la Loire;dans les Pays de la Loire;FR-PDL;44 49 53 72 85
paca;Provence-Alpes-Côte d'Azur;en PACA;FR-PAC;04 05 06 13 83 84", quote = "", colClasses = "character")

la_region <- function(id) {
  r <- as.list(REGIONS[REGIONS$id == id, ])
  if (!length(r$id)) stop("Région inconnue : ", id)
  r$departements <- strsplit(r$departements, " ")[[1]]
  r$statuts <- fichier_statuts(id)
  r
}
fichier_statuts <- function(id) file.path("data", paste0("statuts_", id, ".csv"))

# --- Départements, retrouvés à partir des coordonnées (sans interroger eBird) ---
lire_contours <- function(codes, fichier = "data/departements.json") {
  tout <- jsonlite::fromJSON(fichier, simplifyVector = TRUE, simplifyMatrix = TRUE)
  lapply(tout[codes], \(d) {
    an <- if (is.list(d$anneaux)) d$anneaux else lapply(seq_len(dim(d$anneaux)[1]), \(i) d$anneaux[i, , ])
    # un segment par ligne : x1, y1, x2, y2
    list(nom = d$nom, seg = do.call(rbind, lapply(an, \(a) cbind(a[-nrow(a), , drop = FALSE], a[-1, , drop = FALSE]))))
  })
}

cadre <- function(contours) {
  s <- do.call(rbind, lapply(contours, `[[`, "seg"))
  x <- range(s[, c(1, 3)]); y <- range(s[, c(2, 4)])
  mx <- diff(x) * .1; my <- diff(y) * .1   # un peu resserré, pour zoomer davantage
  c(lng1 = x[1] + mx, lat1 = y[1] + my, lng2 = x[2] - mx, lat2 = y[2] - my)
}

trouver_departement <- function(lat, lng, contours) {
  noms <- vapply(contours, `[[`, "", "nom")
  un <- function(y, x) {
    if (is.na(x) || is.na(y)) return(NA_character_)
    dedans <- vapply(contours, \(d) {
      s <- d$seg; k <- (s[, 2] > y) != (s[, 4] > y)
      sum(x < (s[k, 3] - s[k, 1]) * (y - s[k, 2]) / (s[k, 4] - s[k, 2]) + s[k, 1]) %% 2 == 1
    }, TRUE)
    if (any(dedans)) return(noms[dedans][[1]])
    # en mer ou en bordure : département le plus proche
    kx <- cos(y * pi / 180)
    dist <- vapply(contours, \(d) {
      s <- d$seg; dx <- (s[, 3] - s[, 1]) * kx; dy <- s[, 4] - s[, 2]
      px <- (x - s[, 1]) * kx; py <- y - s[, 2]
      t <- pmin(1, pmax(0, (px * dx + py * dy) / pmax(dx^2 + dy^2, 1e-12)))
      min((px - t * dx)^2 + (py - t * dy)^2)
    }, 0)
    noms[[which.min(dist)]]
  }
  unname(mapply(un, lat, lng))
}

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
  st <- st[!is.na(st$nom_sci), ]                # lignes vides laissées par Excel
  valides <- setdiff(names(COULEURS), "à classer")
  faux <- setdiff(na.omit(c(st$statut, st$statut_hiver)), valides)
  if (length(faux)) stop("Statut inconnu dans le tableau : ", paste(faux, collapse = ", "))
  # une case statut vide ne bloque plus tout le portail : l'espèce sort « à classer »
  if (anyNA(st$statut)) message(basename(fichier), " : statut vide, donc « à classer » : ",
                                paste(st$nom_fr[is.na(st$statut)], collapse = ", "))
  # "Ardea ibis|Bubulcus ibis" -> une ligne par nom scientifique
  noms <- strsplit(st$nom_sci, "|", fixed = TRUE)
  st <- st[rep(seq_len(nrow(st)), lengths(noms)), ]
  st$espece <- vapply(noms, `[`, "", 1)[match(st$nom_sci, unique(st$nom_sci))]
  st$cle <- trimws(unlist(noms))
  # un ancien nom ("A|B" : B) devenu une espèce à part entière sur une autre ligne :
  # c'est la ligne de l'espèce qui compte
  st <- st[st$cle == st$espece | !st$cle %in% st$espece, ]
  doublons <- unique(st$cle[duplicated(st$cle)])
  if (length(doublons)) stop("Espèce en double : ", paste(doublons, collapse = ", "))
  st[c("cle", "espece", "nom_fr", "statut", "statut_hiver", "sensible")]
}

# --- Raretés nationales : espèces à soumettre au CHN
# L'alerte s'affiche pour : chn = oui dans data/chn.csv, OU statut "exceptionnel" dans la région.
# Écris chn = non pour qu'une espèce n'ait jamais l'alerte, même si elle est "exceptionnel".
# Une seule liste pour toutes les régions. Sans ce fichier, aucun symbole n'est affiché.
lire_chn <- function(fichier = "data/chn.csv") {
  if (!file.exists(fichier)) return(character())
  d <- read.csv2(fichier, fileEncoding = "UTF-8-BOM", na.strings = "", strip.white = TRUE,
                 colClasses = "character")
  if (!all(c("nom_sci", "chn") %in% names(d)))
    stop("data/chn.csv doit contenir les colonnes nom_sci et chn, séparées par des points-virgules.")
  rep <- tolower(trimws(d$chn))
  faux <- setdiff(na.omit(rep), c("oui", "non"))
  if (length(faux)) stop("data/chn.csv : la colonne chn n'accepte que oui, non ou vide. Trouvé : ", paste(faux, collapse = ", "))
  # le nom principal, et les anciens noms sauf s'ils désignent une autre espèce de la liste
  principaux <- trimws(sub("\\|.*", "", d$nom_sci))
  noms <- function(reponse) {
    l <- strsplit(d$nom_sci[!is.na(rep) & rep == reponse], "|", fixed = TRUE)
    anciens <- trimws(unlist(lapply(l, `[`, -1)))
    unique(c(trimws(vapply(l, `[`, "", 1)), setdiff(anciens, principaux)))
  }
  structure(noms("oui"), jamais = noms("non"))
}

SVG_CHN <- '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 22" width="24" height="22"><path d="M12 2.4 21.8 19.6H2.2Z" fill="#FFE94A" stroke="#E3261B" stroke-width="3" stroke-linejoin="round"/><rect x="10.8" y="7.6" width="2.4" height="6.2" rx="1.1" fill="#E3261B"/><circle cx="12" cy="16.4" r="1.4" fill="#E3261B"/></svg>'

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
# Vue d'ensemble : DEUX requêtes par région
#  - "recent"         : la dernière observation de chaque espèce
#  - "recent/notable" : les observations que eBird juge remarquables
# Puis UNE requête par espèce rare selon NOTRE tableau, mais seulement si elle a du
# nouveau, ou si ses points n'ont pas été rechargés depuis presque un jour.
# Les points déjà trouvés sont gardés dans memoire/<region>.rds
lire_ebird <- function(cle_api, jours, region = "paca", statuts = NULL,
                       max_details = 40, pause = 2, recharge_heures = 23, dossier_memoire = "memoire",
                       base = Sys.getenv("EBIRD_URL", "https://api.ebird.org/v2")) {
  r <- la_region(region)
  pause <- as.numeric(Sys.getenv("EBIRD_PAUSE", pause))
  champs <- c("speciesCode", "sciName", "comName", "locId", "locName", "obsDt", "howMany", "lat", "lng",
              "obsValid", "locationPrivate", "subId", "exoticCategory")
  demander <- function(..., essais = 3) {
    Sys.sleep(pause)                              # on étale les requêtes
    req <- httr2::request(base) |>
      httr2::req_url_path_append("data", "obs", r$ebird, "recent", ...) |>
      httr2::req_url_query(back = jours, includeProvisional = "true", sppLocale = "fr") |>
      httr2::req_headers_redacted("X-eBirdApiToken" = cle_api) |>
      httr2::req_timeout(60) |>
      httr2::req_error(body = \(r) if (httr2::resp_status(r) == 403)
        "eBird refuse la clé : recopie-la depuis https://ebird.org/api/keygen")
    if (essais > 1) req <- httr2::req_retry(req, max_tries = essais)
    d <- jsonlite::fromJSON(httr2::resp_body_string(httr2::req_perform(req)))
    if (!is.data.frame(d) || !nrow(d)) return(NULL)
    for (col in c("howMany", "exoticCategory", "subId")) if (is.null(d[[col]])) d[[col]] <- NA
    d$exoticCategory <- as.character(d$exoticCategory)
    d$subId <- as.character(d$subId)
    d[champs]
  }
  recentes <- demander()
  # On s'arrête plutôt que de publier une page vide : l'ancienne reste en ligne
  if (is.null(recentes)) stop("eBird n'a renvoyé aucune observation pour ", r$nom, " (code ", r$ebird, ").")
  d <- dplyr::bind_rows(recentes, demander("notable"))
  if (!is.null(statuts) && max_details > 0)
    d <- dplyr::bind_rows(d, tous_les_points(recentes, statuts, region, jours, max_details,
                                             recharge_heures, dossier_memoire, demander))
  d <- d[as.Date(substr(d$obsDt, 1, 10)) >= Sys.Date() - jours, ]
  sites <- unique(d[c("lat", "lng")])
  sites$departement <- trouver_departement(sites$lat, sites$lng, lire_contours(r$departements))
  dplyr::left_join(d, sites, by = c("lat", "lng"))
}

# écrit dans le journal (Actions, ou onglet Render de RStudio), même pendant un Knit
journal <- function(...) cat(..., "\n", sep = "", file = stderr())

# Tous les sites des espèces rares, en réutilisant la mémoire autant que possible
tous_les_points <- function(recentes, statuts, region, jours, max_details, recharge_heures, dossier, demander) {
  dir.create(dossier, showWarnings = FALSE)
  fichier <- file.path(dossier, paste0(region, ".rds"))
  arret   <- file.path(dossier, "arret_429")      # posé quand eBird demande de ralentir
  mem <- tryCatch(readRDS(fichier), error = \(e) NULL, warning = \(w) NULL)
  if (!identical(mem$version, 1) || !identical(mem$jours, jours)) mem <- list(version = 1, jours = jours, especes = list())

  # espèces rares (statut habituel ou d'hiver), jamais les espèces sensibles
  rares <- classer(recentes, statuts, character()) |>
    dplyr::mutate(rang = pmin(ifelse(statut %in% STATUTS_RARES, match(statut, STATUTS_RARES), NA),
                              ifelse(hiver & statut_hiver %in% STATUTS_RARES, match(statut_hiver, STATUTS_RARES), NA),
                              na.rm = TRUE)) |>
    dplyr::filter(!is.na(rang), !sensible) |>
    dplyr::distinct(speciesCode, .keep_all = TRUE)
  mem$especes <- mem$especes[intersect(names(mem$especes), rares$speciesCode)]

  maintenant <- as.numeric(Sys.time())
  rares$nouveau <- as.logical(unlist(mapply(\(code, loc, quand) {
    pts <- mem$especes[[code]]$points
    is.null(pts) || !any(pts$locId == loc & pts$obsDt == quand)
  }, rares$speciesCode, rares$locId, rares$obsDt)))
  rares$age <- vapply(rares$speciesCode, \(code) {
    maj <- mem$especes[[code]]$maj
    if (is.null(maj)) Inf else (maintenant - maj) / 3600
  }, 0)
  # d'abord ce qui est nouveau, du plus rare au moins rare, puis les recharges
  file <- rares |> dplyr::filter(nouveau | age >= recharge_heures) |>
    dplyr::arrange(!nouveau, rang, dplyr::desc(age))
  en_attente <- max(0, nrow(file) - max_details)
  file <- utils::head(file, max_details)

  if (file.exists(arret)) {
    if (difftime(Sys.time(), file.mtime(arret), units = "mins") < 60) {
      en_attente <- en_attente + nrow(file); file <- file[0, ]
    } else unlink(arret)
  }
  faites <- 0; echecs <- 0
  for (code in file$speciesCode) {
    pts <- tryCatch(demander(code, essais = 1), error = \(e) e)
    faites <- faites + 1
    if (inherits(pts, "httr2_http_429")) {
      file.create(arret); journal(region, " : eBird demande de ralentir, on garde les points en mémoire."); break
    }
    if (inherits(pts, "error")) {
      echecs <- echecs + 1
      if (echecs >= 3) { journal(region, " : 3 échecs, on garde les points en mémoire."); break }
      next
    }
    vus <- dplyr::bind_rows(pts, recentes[recentes$speciesCode == code, ])
    mem$especes[[code]] <- list(maj = maintenant, points = vus)
  }
  saveRDS(mem, fichier)
  journal(sprintf("%s : %d espèces rares, %d requêtes détaillées%s", region, nrow(rares), faites,
                  if (en_attente) paste0(", ", en_attente, " espèces en attente du prochain passage") else ""))
  dplyr::bind_rows(lapply(mem$especes, `[[`, "points"))
}

STATUTS_RARES <- c("exceptionnel", "très rare", "rare")

# Rattache chaque observation à son statut régional
classer <- function(obs, statuts, liste_chn) {
  obs |>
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
      chn    = (cle %in% liste_chn | espece %in% liste_chn | statut == "exceptionnel") &
        !(cle %in% attr(liste_chn, "jamais") | espece %in% attr(liste_chn, "jamais")),
      sensible = !is.na(sensible) & sensible == "oui") |>
    dplyr::arrange(dplyr::desc(obsDt))
}

# --- Mise en forme : une ligne par espèce et par site ---------------------
# vue = "generale" : statut de base, toutes les espèces
# vue = "hiver"    : seulement les espèces plus rares en hiver que le reste de l'année
preparer <- function(obs, statuts, masquer_sites_prives = TRUE, vue = "generale",
                     liste_chn = lire_chn()) {
  obs <- classer(obs, statuts, liste_chn)

  if (vue == "hiver")
    obs <- obs |>
      dplyr::filter(hiver, statut_hiver %in% STATUTS_RARES,
                    match(statut_hiver, names(COULEURS)) < match(statut, names(COULEURS))) |>
      dplyr::mutate(statut = statut_hiver)

  # une ligne par espèce et par site (la plus récente). Pour une espèce sensible,
  # une seule par département, pour ne pas révéler le nombre de sites
  obs <- obs |>
    dplyr::mutate(site = ifelse(sensible, departement, locId)) |>
    dplyr::distinct(espece, site, .keep_all = TRUE) |>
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
    dplyr::mutate(id = as.character(dplyr::row_number())) |>
    dplyr::select(id, nom, sci = espece, statut, rang, date, jour, howMany, lieu, departement,
                  sensible, chn, obsValid, subId, lat_carte, lng_carte)
}

# Une ligne par espèce : la plus récente, avec le nombre de sites et les départements
par_espece <- function(obs) {
  obs |>
    dplyr::mutate(n_sites = dplyr::n(), departements = paste(sort(unique(departement)), collapse = ", "),
                  .by = sci) |>
    dplyr::arrange(rang, dplyr::desc(date), as.integer(id)) |>
    dplyr::distinct(sci, .keep_all = TRUE)
}

lien_liste <- function(id) ifelse(is.na(id), "",
  sprintf('<a href="https://ebird.org/checklist/%s" target="_blank" rel="noopener">Voir sur eBird</a>', id))
