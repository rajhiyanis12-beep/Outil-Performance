# =====================================================================
#  Directions_V4.R  --  regrouper des familles de métier sous une
#                        direction commune
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier : tout se teste dans la console.
#
#  Chargement   :  source("Directions_V4.R")   (après Referentiel_V4.R)
#  Vérification :  tester_directions()
#
#  UNE DIRECTION regroupe plusieurs familles de métier - un niveau
#  au-dessus de l'arborescence déjà en place (Referentiel_V4.R), sans
#  en changer la forme : une famille garde exactement son id, son nom,
#  ses services, comme avant. Une direction n'est qu'une étiquette
#  posée sur certaines familles, persistée à part (le même principe
#  que les comptes utilisateurs) plutôt que d'imposer un niveau
#  d'imbrication supplémentaire à tout le code qui parcourt déjà
#  l'arborescence sous sa forme actuelle - navigation, slugs, écrans
#  de comparaison, tout continue de fonctionner sans modification.
#
#  Une famille appartient à UNE SEULE direction à la fois. Une famille
#  qui n'a encore été assignée à aucune direction reste malgré tout
#  accessible : familles_sans_direction() la retrouve, pour ne jamais
#  rendre un périmètre existant inatteignable simplement parce que
#  cette fonctionnalité est arrivée après lui.
# =====================================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop('Paquet manquant. install.packages("jsonlite")', call. = FALSE)
}


## ------------------------------------------------------------------ ##
##  1. STRUCTURE ET CRUD EN MEMOIRE                                    ##
## ------------------------------------------------------------------ ##

nouvelle_liste_directions <- function() list()

direction <- function(id, nom, familles = character(0)) {
  list(id = as.character(id), nom = as.character(nom),
      familles = as.character(unlist(familles)))
}

ajouter_direction <- function(liste, id, nom) {
  if (!valider_id(id)) {
    stop("Identifiant invalide : minuscules, chiffres et tirets.", call. = FALSE)
  }
  if (!is.null(trouver(liste, id))) {
    stop(paste0("La direction ", id, " existe déjà."), call. = FALSE)
  }
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  liste[[length(liste) + 1]] <- direction(id, trimws(nom))
  liste
}

renommer_direction <- function(liste, id, nom) {
  k <- position(liste, id)
  if (k == 0) stop("Direction introuvable.", call. = FALSE)
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  liste[[k]]$nom <- trimws(nom)
  liste
}

# Supprimer une direction ne supprime aucune famille : elles redeviennent
# simplement "sans direction", exactement comme avant que cette
# fonctionnalité n'existe.
supprimer_direction <- function(liste, id) {
  k <- position(liste, id)
  if (k == 0) stop("Direction introuvable.", call. = FALSE)
  liste[-k]
}

# Assigne une famille à une direction, en la retirant d'abord de toute
# autre direction qui la contiendrait déjà : une famille n'est jamais
# comptée deux fois.
assigner_famille <- function(liste, direction_id, famille_id) {
  k <- position(liste, direction_id)
  if (k == 0) stop("Direction introuvable.", call. = FALSE)
  for (i in seq_along(liste)) {
    liste[[i]]$familles <- setdiff(liste[[i]]$familles, famille_id)
  }
  liste[[k]]$familles <- c(liste[[k]]$familles, famille_id)
  liste
}

# Retire une famille de sa direction (elle redevient "sans direction"),
# sans qu'il soit nécessaire de savoir laquelle la contenait.
retirer_famille <- function(liste, famille_id) {
  for (i in seq_along(liste)) {
    liste[[i]]$familles <- setdiff(liste[[i]]$familles, famille_id)
  }
  liste
}

# La direction d'une famille donnée, ou NA si elle n'en a aucune.
direction_de_famille <- function(liste, famille_id) {
  for (d in liste) {
    if (famille_id %in% d$familles) return(d$id)
  }
  NA_character_
}

# Les familles du référentiel qui n'appartiennent encore à aucune
# direction - jamais perdues, seulement pas encore rangées.
familles_sans_direction <- function(liste, ref) {
  toutes <- vapply(ref, function(f) f$id, character(1))
  assignees <- unique(unlist(lapply(liste, function(d) d$familles)))
  setdiff(toutes, assignees)
}

# Tous les slugs de périmètres (feuilles de l'arborescence) qui vivent
# sous les familles d'une direction donnée - la matière première pour
# comparer ou regrouper au niveau d'une direction entière plutôt que
# famille par famille. Suppose lister_perimetres() déjà chargée
# (Referentiel_V4.R).
perimetres_direction <- function(liste, ref, direction_id) {
  k <- position(liste, direction_id)
  if (k == 0) return(character(0))
  fam_ids <- liste[[k]]$familles
  if (length(fam_ids) == 0) return(character(0))
  p <- lister_perimetres(ref)
  if (nrow(p) == 0) return(character(0))
  p$slug[p$famille_id %in% fam_ids]
}


## ------------------------------------------------------------------ ##
##  2. PERSISTANCE VERSIONNEE (meme principe que les utilisateurs)     ##
## ------------------------------------------------------------------ ##

DOSSIER_VERSIONS_DIRECTIONS <- "versions_directions"

chemin_versions_directions <- function(racine = DOSSIER_DONNEES) {
  file.path(racine, DOSSIER_VERSIONS_DIRECTIONS)
}

# Un fichier relu n'est jamais fiable : chaque champ récupère une
# valeur par défaut s'il manque, plutôt que de faire planter le
# chargement - le même principe que partout ailleurs dans l'outil.
.normaliser_directions <- function(x) {
  if (!is.list(x)) return(list())
  prem <- function(v, defaut) if (is.null(v) || length(v) == 0) defaut else v[[1]]
  propre <- lapply(x, function(d) {
    id <- as.character(prem(d$id, ""))
    if (!nzchar(id)) return(NULL)
    list(id = id, nom = as.character(prem(d$nom, id)),
        familles = as.character(unlist(d$familles)))
  })
  Filter(Negate(is.null), propre)
}

enregistrer_directions <- function(liste, libelle = "",
                                   auteur = Sys.getenv("USERNAME"),
                                   racine = DOSSIER_DONNEES) {
  dossier <- chemin_versions_directions(racine)
  if (!dir.exists(dossier)) dir.create(dossier, recursive = TRUE)

  horodatage <- format(Sys.time(), "%Y%m%d-%H%M%OS3")
  chemin <- file.path(dossier, paste0("directions-", horodatage, ".json"))

  contenu <- list(
    horodatage = horodatage,
    date       = format(Sys.time(), "%d/%m/%Y %H:%M:%S"),
    auteur     = if (nzchar(auteur)) auteur else "inconnu",
    libelle    = as.character(libelle),
    directions = liste
  )
  jsonlite::write_json(contenu, chemin, auto_unbox = TRUE, pretty = TRUE)
  invisible(chemin)
}

lister_versions_directions <- function(racine = DOSSIER_DONNEES) {
  vide <- data.frame(fichier = character(0), date = character(0),
                     auteur = character(0), libelle = character(0),
                     stringsAsFactors = FALSE)
  dossier <- chemin_versions_directions(racine)
  if (!dir.exists(dossier)) return(vide)

  fichiers <- list.files(dossier, pattern = "^directions-.*\\.json$",
                         full.names = TRUE)
  if (length(fichiers) == 0) return(vide)

  lignes <- lapply(fichiers, function(f) {
    x <- try(jsonlite::fromJSON(f, simplifyVector = FALSE), silent = TRUE)
    if (inherits(x, "try-error") || is.null(x$directions)) return(NULL)
    data.frame(
      fichier = f,
      date    = if (is.null(x$date))    "" else as.character(x$date[[1]]),
      auteur  = if (is.null(x$auteur))  "" else as.character(x$auteur[[1]]),
      libelle = if (is.null(x$libelle)) "" else as.character(x$libelle[[1]]),
      stringsAsFactors = FALSE)
  })
  lignes <- Filter(Negate(is.null), lignes)
  if (length(lignes) == 0) return(vide)

  d <- do.call(rbind, lignes)
  d[order(basename(d$fichier), decreasing = TRUE), , drop = FALSE]
}

charger_version_directions <- function(chemin) {
  if (!file.exists(chemin)) return(NULL)
  x <- try(jsonlite::fromJSON(chemin, simplifyVector = FALSE), silent = TRUE)
  if (inherits(x, "try-error") || is.null(x$directions)) return(NULL)
  .normaliser_directions(x$directions)
}

# La liste courante : la version la plus récente enregistrée. Aucune
# direction encore créée -> liste vide, jamais une erreur.
charger_directions <- function(racine = DOSSIER_DONNEES) {
  l <- lister_versions_directions(racine)
  if (nrow(l) == 0) return(nouvelle_liste_directions())
  d <- charger_version_directions(l$fichier[1])
  if (is.null(d)) nouvelle_liste_directions() else d
}


## ------------------------------------------------------------------ ##
##  3. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

tester_directions <- function() {
  total <- 0; ok <- 0
  v <- function(intitule, condition) {
    total <<- total + 1
    if (isTRUE(condition)) ok <<- ok + 1
    cat(if (isTRUE(condition)) "  OK    " else "  ECHEC ", intitule, "\n", sep = "")
  }
  refuse <- function(intitule, expr) {
    total <<- total + 1
    r <- try(expr, silent = TRUE)
    if (inherits(r, "try-error")) ok <<- ok + 1
    cat(if (inherits(r, "try-error")) "  OK    " else "  ECHEC ",
        intitule, "\n", sep = "")
  }

  cat("CRUD en mémoire\n")
  liste <- nouvelle_liste_directions()
  liste <- ajouter_direction(liste, "nord", "Direction Nord")
  liste <- ajouter_direction(liste, "sud", "Direction Sud")
  v("2 directions créées", length(liste) == 2)
  refuse("identifiant invalide refusé", ajouter_direction(liste, "Nord!", "X"))
  refuse("direction en double refusée", ajouter_direction(liste, "nord", "Autre"))
  refuse("libellé vide refusé", ajouter_direction(liste, "est", "  "))

  liste <- renommer_direction(liste, "nord", "Nord (renommée)")
  v("renommage appliqué", identical(trouver(liste, "nord")$nom, "Nord (renommée)"))
  refuse("renommage d'une direction inconnue", renommer_direction(liste, "zzz", "X"))

  cat("Assignation des familles\n")
  liste <- assigner_famille(liste, "nord", "sip")
  liste <- assigner_famille(liste, "nord", "amendes")
  v("2 familles sous nord", identical(sort(trouver(liste, "nord")$familles),
                                      c("amendes", "sip")))
  v("direction de sip = nord", identical(direction_de_famille(liste, "sip"), "nord"))
  v("direction d'une famille non assignée = NA",
    is.na(direction_de_famille(liste, "inconnue")))

  # Réassigner une famille déjà prise ailleurs la déplace, sans jamais
  # la compter dans les deux directions à la fois.
  liste <- assigner_famille(liste, "sud", "sip")
  v("sip est passée sous sud", identical(direction_de_famille(liste, "sip"), "sud"))
  v("nord ne garde qu'amendes", identical(trouver(liste, "nord")$familles, "amendes"))

  liste <- retirer_famille(liste, "amendes")
  v("amendes n'a plus de direction", is.na(direction_de_famille(liste, "amendes")))
  v("nord n'a plus aucune famille", length(trouver(liste, "nord")$familles) == 0)

  refuse("assignation vers une direction inconnue",
        assigner_famille(liste, "zzz", "sip"))

  cat("Familles sans direction\n")
  source_ref_dispo <- exists("nouveau_referentiel")
  if (source_ref_dispo) {
    ref <- nouveau_referentiel()
    ref <- ajouter_famille(ref, "sip", "SIP")
    ref <- ajouter_famille(ref, "amendes", "Amendes")
    ref <- ajouter_famille(ref, "cf", "Contrôle fiscal")
    liste2 <- nouvelle_liste_directions()
    liste2 <- ajouter_direction(liste2, "nord", "Nord")
    liste2 <- assigner_famille(liste2, "nord", "sip")
    v("amendes et cf restent accessibles sans direction",
      setequal(familles_sans_direction(liste2, ref), c("amendes", "cf")))
  } else {
    v("Referentiel_V4.R non chargé : test sauté", TRUE)
  }

  cat("Perimetres d'une direction\n")
  if (source_ref_dispo) {
    ref3 <- nouveau_referentiel()
    ref3 <- ajouter_famille(ref3, "sip", "SIP")
    ref3 <- ajouter_service(ref3, "sip", "lyon1", "SIP Lyon 1")
    ref3 <- ajouter_service(ref3, "sip", "lyon2", "SIP Lyon 2")
    ref3 <- ajouter_famille(ref3, "amendes", "Amendes")
    ref3 <- ajouter_service(ref3, "amendes", "lyon", "Amendes Lyon")
    liste3 <- nouvelle_liste_directions()
    liste3 <- ajouter_direction(liste3, "nord", "Nord")
    liste3 <- assigner_famille(liste3, "nord", "sip")
    p <- perimetres_direction(liste3, ref3, "nord")
    v("2 périmètres sous la direction (les 2 services SIP)", length(p) == 2)
    v("le périmètre Amendes n'y est pas", !("amendes__lyon" %in% p))
    v("direction inconnue -> aucun périmètre",
      length(perimetres_direction(liste3, ref3, "zzz")) == 0)
  } else {
    v("Referentiel_V4.R non chargé : test sauté", TRUE)
  }

  cat("Enregistrement et relecture\n")
  tmp <- file.path(tempdir(), paste0("directions-test-", as.integer(Sys.time())))
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  v("aucune direction au départ", length(charger_directions(tmp)) == 0)
  f <- enregistrer_directions(liste, "test initial", "moi", racine = tmp)
  v("le fichier existe", file.exists(f))
  relu <- charger_directions(tmp)
  v("2 directions relues", length(relu) == 2)
  v("familles conservées (vecteur, même avec un seul élément)",
    identical(trouver(relu, "sud")$familles, "sip"))
  v("libellé conservé", identical(trouver(relu, "nord")$nom, "Nord (renommée)"))

  # Deux enregistrements de suite créent deux fichiers distincts, jamais
  # un écrasement - le même principe que le référentiel et les comptes.
  Sys.sleep(0.01)
  enregistrer_directions(liste, "deuxieme version", "moi", racine = tmp)
  v("2 versions dans l'historique", nrow(lister_versions_directions(tmp)) == 2)

  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
