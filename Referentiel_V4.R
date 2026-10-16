# =====================================================================
#  Referentiel_SIP.R  --  l'arborescence métier, et rien d'autre
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier : tout se teste dans la console.
#
#  Chargement   :  source("Referentiel_SIP.R")
#  Verification :  tester_referentiel()
#
#  L'ARBORESCENCE
#    famille de métier
#      +-- service
#            +-- sous-métier  (facultatif)
#
#  UN PERIMETRE est une FEUILLE de cet arbre : le dernier niveau
#  atteignable. Un service sans sous-métier est donc lui-même un
#  périmètre ; un service qui en a devient un simple conteneur, et ce
#  sont ses sous-métiers qui portent les donnees.
#
#  C'est le choix structurant du module : il evite d'avoir a decider ou
#  ranger les chiffres quand un service et ses sous-métiers en ont tous
#  les deux, et donc de produire des totaux qui ne se recoupent pas.
#
#  A CHAQUE PERIMETRE correspond un dossier sur le disque, et dans ce
#  dossier un sous-dossier par année :
#
#      donnees/périmètres/<slug-du-périmètre>/<année>/versions/
#
#  Le slug est calcule a partir des identifiants, jamais des libellés :
#  renommer un service ne doit pas rendre ses donnees introuvables.
# =====================================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop('Paquet manquant. install.packages("jsonlite")', call. = FALSE)
}

# Racine de toutes les donnees, relative au repertoire de travail.
DOSSIER_DONNEES <- "donnees"


## ------------------------------------------------------------------ ##
##  1. IDENTIFIANTS                                                    ##
## ------------------------------------------------------------------ ##

# Transforme un libellé en identifiant utilisable dans un chemin de
# fichier : minuscules, sans accent, sans espace.
#
#   "Contrôle Fiscal"  ->  "contrôle-fiscal"
#
# iconv avec ASCII//TRANSLIT convertit les accents ; le sub qui suit
# elimine tout ce qui n'est ni lettre ni chiffre. Un identifiant vide
# apres nettoyage est refuse par valider_id(), pas silencieusement
# remplace : mieux vaut un message que deux périmètres nommes "x".
slugifier <- function(x) {
  x <- as.character(x)
  if (length(x) != 1 || is.na(x)) return("")
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "-", x)
  x <- gsub("^-+|-+$", "", x)
  x
}

# Un identifiant valide : au moins un caractère, et déjà sous forme de
# slug. On vérifie plutôt que de corriger en silence, pour que
# l'utilisateur voie ce qui ne va pas.
valider_id <- function(id) {
  id <- as.character(id)
  length(id) == 1 && !is.na(id) && nzchar(id) &&
    grepl("^[a-z0-9]+(-[a-z0-9]+)*$", id)
}


## ------------------------------------------------------------------ ##
##  2. CONSTRUCTEURS                                                   ##
## ------------------------------------------------------------------ ##

# Comme dans le moteur : un constructeur garantit que l'objet créé a
# tous ses champs, et le code appelant n'a plus a s'en soucier.

sous_metier <- function(id, nom) {
  list(id = as.character(id), nom = as.character(nom))
}

service <- function(id, nom, sous_metiers = list()) {
  list(id = as.character(id), nom = as.character(nom),
       sous_metiers = sous_metiers)
}

famille <- function(id, nom, services = list()) {
  list(id = as.character(id), nom = as.character(nom),
       services = services)
}

# Un referentiel vide : l'outil demarre sans aucune famille, comme il
# demarre sans aucun indicateur.
nouveau_referentiel <- function() list()


## ------------------------------------------------------------------ ##
##  3. LECTURE DE L'ARBRE                                              ##
## ------------------------------------------------------------------ ##

# Retrouve un element par son identifiant dans une liste. Renvoie NULL
# s'il n'existe pas - jamais une erreur : ces fonctions sont appelees
# depuis l'interface, ou un identifiant peut toujours être perime.
trouver <- function(liste, id) {
  if (is.null(liste) || length(liste) == 0) return(NULL)
  for (e in liste) if (identical(e$id, id)) return(e)
  NULL
}

position <- function(liste, id) {
  if (is.null(liste) || length(liste) == 0) return(0L)
  for (k in seq_along(liste)) if (identical(liste[[k]]$id, id)) return(k)
  0L
}

# Tous les périmètres de l'arbre, sous forme de tableau.
# Une ligne par FEUILLE : un service sans sous-métier, ou un
# sous-métier. C'est la liste dans laquelle l'utilisateur choisira.
# Un niveau qui commence déjà par le précédent ne se repete pas dans
# le libellé : un service nommé "SIP Caluire" sous la famille "SIP"
# donne "SIP Caluire", pas "SIP / SIP Caluire". La comparaison se fait
# caractère par caractère (pas par regex) pour rester sure même si un
# nom contient des caractères speciaux, et exige un vrai mot complet
# (un espace ou la fin de chaîne juste apres le prefixe) : "SIP" est un
# prefixe de "SIP Caluire" mais pas de "SIPX", qui resterait distinct.
.prefixe_direct <- function(prefixe, texte) {
  p <- tolower(trimws(prefixe)); t <- tolower(trimws(texte))
  if (!nzchar(p) || nchar(t) < nchar(p)) return(FALSE)
  if (substr(t, 1, nchar(p)) != p) return(FALSE)
  suite <- substr(t, nchar(p) + 1, nchar(p) + 1)
  suite == "" || suite == " "
}

construire_libelle <- function(...) {
  parts <- c(...)
  parts <- parts[nzchar(trimws(parts))]
  if (length(parts) == 0) return("")
  retenu <- trimws(parts[1])
  if (length(parts) > 1) {
    for (p in parts[-1]) {
      p <- trimws(p)
      retenu <- if (.prefixe_direct(retenu, p)) p else paste(retenu, p, sep = " / ")
    }
  }
  retenu
}

lister_perimetres <- function(ref) {
  vide <- data.frame(slug = character(0),
                     famille_id = character(0), famille_nom = character(0),
                     service_id = character(0), service_nom = character(0),
                     sous_id = character(0), sous_nom = character(0),
                     libelle = character(0), stringsAsFactors = FALSE)
  if (is.null(ref) || length(ref) == 0) return(vide)

  lignes <- list()
  for (f in ref) {
    if (is.null(f$services) || length(f$services) == 0) next
    for (s in f$services) {
      sm <- s$sous_metiers
      if (is.null(sm) || length(sm) == 0) {
        # Service sans sous-métier : c'est lui la feuille.
        lignes[[length(lignes) + 1]] <- data.frame(
          slug = slug_perimetre(f$id, s$id, NULL),
          famille_id = f$id, famille_nom = f$nom,
          service_id = s$id, service_nom = s$nom,
          sous_id = "", sous_nom = "",
          libelle = construire_libelle(f$nom, s$nom),
          stringsAsFactors = FALSE)
      } else {
        for (m in sm) {
          lignes[[length(lignes) + 1]] <- data.frame(
            slug = slug_perimetre(f$id, s$id, m$id),
            famille_id = f$id, famille_nom = f$nom,
            service_id = s$id, service_nom = s$nom,
            sous_id = m$id, sous_nom = m$nom,
            libelle = construire_libelle(f$nom, s$nom, m$nom),
            stringsAsFactors = FALSE)
        }
      }
    }
  }
  if (length(lignes) == 0) return(vide)
  do.call(rbind, lignes)
}


## ------------------------------------------------------------------ ##
##  4. CHEMINS SUR LE DISQUE                                           ##
## ------------------------------------------------------------------ ##

# Identifiant de dossier d'un périmètre. Construit sur les id, jamais
# sur les libellés : renommer un service ne doit pas rendre ses donnees
# introuvables.
slug_perimetre <- function(famille_id, service_id, sous_id = NULL) {
  parts <- c(as.character(famille_id), as.character(service_id))
  if (!is.null(sous_id) && length(sous_id) == 1 &&
      !is.na(sous_id) && nzchar(sous_id)) {
    parts <- c(parts, as.character(sous_id))
  }
  paste(parts, collapse = "__")
}

# Dossier d'un périmètre, ou d'une de ses années.
chemin_perimetre <- function(slug, annee = NULL,
                             racine = DOSSIER_DONNEES) {
  p <- file.path(racine, "perimetres", slug)
  if (!is.null(annee) && length(annee) == 1 && !is.na(annee)) {
    p <- file.path(p, as.character(annee))
  }
  p
}

# Dossier des versions d'un périmètre pour une année donnee. C'est ce
# chemin qu'on passera a enregistrer_version() et lister_versions() :
# le module Historique fonctionne déjà avec un dossier en parametre,
# il n'y a donc rien a y modifier.
chemin_versions <- function(slug, annee, racine = DOSSIER_DONNEES) {
  file.path(chemin_perimetre(slug, annee, racine), "versions")
}

# Années existantes d'un périmètre, les plus recentes en premier.
# Deduites des dossiers presents : pas de liste a tenir a jour en
# parallele, donc pas de risque de divergence entre les deux.
lister_annees <- function(slug, racine = DOSSIER_DONNEES) {
  p <- chemin_perimetre(slug, NULL, racine)
  if (!dir.exists(p)) return(character(0))
  d <- list.dirs(p, full.names = FALSE, recursive = FALSE)
  d <- d[grepl("^[0-9]{4}$", d)]
  sort(d, decreasing = TRUE)
}

# Crée le dossier d'une année. Renvoie TRUE si l'année a été créée,
# FALSE si elle existait déjà.
creer_annee <- function(slug, annee, racine = DOSSIER_DONNEES) {
  if (!grepl("^[0-9]{4}$", as.character(annee))) {
    stop("Année invalide : quatre chiffres attendus.", call. = FALSE)
  }
  p <- chemin_perimetre(slug, annee, racine)
  if (dir.exists(p)) return(FALSE)
  dir.create(file.path(p, "versions"), recursive = TRUE)
  TRUE
}


## ------------------------------------------------------------------ ##
##  5. VERROUILLAGE DES ANNEES                                         ##
## ------------------------------------------------------------------ ##

# Une année verrouillée reste consultable mais ne peut plus être
# modifiée. Le verrou est un simple fichier témoin dans le dossier de
# l'année : rien a tenir a jour ailleurs, et son existence se lit d'un
# coup d'oeil dans l'explorateur de fichiers.
#
# Ce n'est PAS une sécurité : quiconque a accès au dossier peut
# supprimer le fichier. C'est un garde-fou contre la fausse manoeuvre,
# ce qui est exactement le besoin - empecher de modifier par megarde
# une année déjà restituee.
chemin_verrou <- function(slug, annee, racine = DOSSIER_DONNEES) {
  file.path(chemin_perimetre(slug, annee, racine), "VERROUILLEE")
}

annee_verrouillee <- function(slug, annee, racine = DOSSIER_DONNEES) {
  file.exists(chemin_verrou(slug, annee, racine))
}

verrouiller_annee <- function(slug, annee, auteur = Sys.getenv("USERNAME"),
                              racine = DOSSIER_DONNEES) {
  p <- chemin_perimetre(slug, annee, racine)
  if (!dir.exists(p)) stop("Cette année n'existe pas.", call. = FALSE)
  writeLines(c(paste("Verrouillee le", format(Sys.time(), "%d/%m/%Y %H:%M")),
               paste("par", if (nzchar(auteur)) auteur else "inconnu")),
             chemin_verrou(slug, annee, racine))
  invisible(TRUE)
}

deverrouiller_annee <- function(slug, annee, racine = DOSSIER_DONNEES) {
  f <- chemin_verrou(slug, annee, racine)
  if (file.exists(f)) file.remove(f)
  invisible(TRUE)
}


## ------------------------------------------------------------------ ##
##  6. MODIFICATION DE L'ARBRE                                         ##
## ------------------------------------------------------------------ ##

# Toutes ces fonctions suivent la même convention :
#   - elles reçoivent le référentiel et renvoient le référentiel modifié
#   - elles ne modifient rien sur place : le code appelant reaffecte
#   - en cas de refus, elles s'arretent avec un message explicite
#
# Le refus par stop() plutot qu'un renvoi silencieux est deliberer :
# côté Shiny, on entoure l'appel d'un try() et on affiche le message a
# l'utilisateur. Une fonction qui echoue doit le dire.

ajouter_famille <- function(ref, id, nom) {
  if (!valider_id(id)) {
    stop("Identifiant invalide : minuscules, chiffres et tirets.", call. = FALSE)
  }
  if (!is.null(trouver(ref, id))) {
    stop(paste0("La famille ", id, " existe deja."), call. = FALSE)
  }
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  ref[[length(ref) + 1]] <- famille(id, trimws(nom))
  ref
}

renommer_famille <- function(ref, id, nom) {
  k <- position(ref, id)
  if (k == 0) stop("Famille introuvable.", call. = FALSE)
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  ref[[k]]$nom <- trimws(nom)
  ref
}

# La suppression d'une famille emporte ses services et sous-métiers.
# Les DONNEES, elles, restent sur le disque : on ne supprime jamais un
# dossier de périmètre depuis l'interface. Une arborescence se corrige,
# des chiffres déjà restitues ne se detruisent pas d'un clic.
supprimer_famille <- function(ref, id) {
  k <- position(ref, id)
  if (k == 0) stop("Famille introuvable.", call. = FALSE)
  ref[[k]] <- NULL
  ref
}

ajouter_service <- function(ref, famille_id, id, nom) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  if (!valider_id(id)) {
    stop("Identifiant invalide : minuscules, chiffres et tirets.", call. = FALSE)
  }
  if (!is.null(trouver(ref[[kf]]$services, id))) {
    stop(paste0("Le service ", id, " existe deja dans cette famille."),
         call. = FALSE)
  }
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  ref[[kf]]$services[[length(ref[[kf]]$services) + 1]] <- service(id, trimws(nom))
  ref
}

renommer_service <- function(ref, famille_id, id, nom) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  ks <- position(ref[[kf]]$services, id)
  if (ks == 0) stop("Service introuvable.", call. = FALSE)
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  ref[[kf]]$services[[ks]]$nom <- trimws(nom)
  ref
}

supprimer_service <- function(ref, famille_id, id) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  ks <- position(ref[[kf]]$services, id)
  if (ks == 0) stop("Service introuvable.", call. = FALSE)
  ref[[kf]]$services[[ks]] <- NULL
  ref
}

# Ajouter un sous-métier a un service qui n'en avait pas change sa
# nature : il cesse d'être un périmètre pour devenir un conteneur.
# Ses donnees déjà saisies ne sont pas perdues - leur dossier existe
# toujours - mais elles ne sont plus atteignables depuis l'interface.
# D'ou l'avertissement renvoye par cette fonction, a afficher a
# l'utilisateur avant qu'il valide.
avertissement_sous_metier <- function(ref, famille_id, service_id,
                                      racine = DOSSIER_DONNEES) {
  kf <- position(ref, famille_id)
  if (kf == 0) return("")
  s <- trouver(ref[[kf]]$services, service_id)
  if (is.null(s)) return("")
  if (!is.null(s$sous_metiers) && length(s$sous_metiers) > 0) return("")

  slug <- slug_perimetre(famille_id, service_id, NULL)
  annees <- lister_annees(slug, racine)
  if (length(annees) == 0) return("")
  paste0("Ce service porte déjà des données (", length(annees),
         " année(s)). En lui ajoutant un sous-métier, il devient un ",
         "conteneur et ces données ne seront plus accessibles depuis ",
         "l'interface. Elles restent sur le disque.")
}

ajouter_sous_metier <- function(ref, famille_id, service_id, id, nom) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  ks <- position(ref[[kf]]$services, service_id)
  if (ks == 0) stop("Service introuvable.", call. = FALSE)
  if (!valider_id(id)) {
    stop("Identifiant invalide : minuscules, chiffres et tirets.", call. = FALSE)
  }
  if (!is.null(trouver(ref[[kf]]$services[[ks]]$sous_metiers, id))) {
    stop(paste0("Le sous-metier ", id, " existe deja dans ce service."),
         call. = FALSE)
  }
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  n <- length(ref[[kf]]$services[[ks]]$sous_metiers)
  ref[[kf]]$services[[ks]]$sous_metiers[[n + 1]] <- sous_metier(id, trimws(nom))
  ref
}

renommer_sous_metier <- function(ref, famille_id, service_id, id, nom) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  ks <- position(ref[[kf]]$services, service_id)
  if (ks == 0) stop("Service introuvable.", call. = FALSE)
  km <- position(ref[[kf]]$services[[ks]]$sous_metiers, id)
  if (km == 0) stop("Sous-métier introuvable.", call. = FALSE)
  if (!nzchar(trimws(nom))) stop("Le libellé est obligatoire.", call. = FALSE)
  ref[[kf]]$services[[ks]]$sous_metiers[[km]]$nom <- trimws(nom)
  ref
}

supprimer_sous_metier <- function(ref, famille_id, service_id, id) {
  kf <- position(ref, famille_id)
  if (kf == 0) stop("Famille introuvable.", call. = FALSE)
  ks <- position(ref[[kf]]$services, service_id)
  if (ks == 0) stop("Service introuvable.", call. = FALSE)
  km <- position(ref[[kf]]$services[[ks]]$sous_metiers, id)
  if (km == 0) stop("Sous-métier introuvable.", call. = FALSE)
  ref[[kf]]$services[[ks]]$sous_metiers[[km]] <- NULL
  ref
}


## ------------------------------------------------------------------ ##
##  7. PERSISTANCE, PAR VERSIONS HORODATEES                            ##
## ------------------------------------------------------------------ ##
#
#  Même principe que pour le parametrage des indicateurs : chaque
#  enregistrement crée un NOUVEAU fichier horodaté, jamais une
#  reecriture du même fichier. Sur un poste unique ce n'etait qu'une
#  prudence ; des que plusieurs administrateurs travaillent en même
#  temps - sur une VM partagee par exemple - un seul fichier reecrit a
#  chaque modification est une vraie perte de donnees possible : le
#  dernier a enregistrer efface le travail de l'autre, sans
#  avertissement. Avec des versions horodatees, rien n'est jamais
#  efface, et on peut toujours revenir en arrière.
#
#  L'horodatage descend a la milliseconde (%OS3), plus fin que celui
#  des versions d'indicateurs : la, chaque enregistrement suit un clic
#  explicite, espace d'au moins quelques secondes par la frappe d'un
#  libellé. Ici, chaque modification de l'arborescence s'enregistre
#  immediatement et automatiquement - deux modifications rapprochees
#  pourraient sinon tomber sur le même horodatage a la seconde pres et
#  se remplacer l'une l'autre, ce qui serait exactement le defaut qu'on
#  cherche a corriger.

DOSSIER_VERSIONS_REFERENTIEL <- "versions_referentiel"

chemin_versions_referentiel <- function(racine = DOSSIER_DONNEES) {
  file.path(racine, DOSSIER_VERSIONS_REFERENTIEL)
}

# Normalise une structure de referentiel relue depuis un fichier : comme
# pour les indicateurs, un fichier relu n'est jamais fiable, chaque
# champ récupère une valeur par défaut s'il manque.
.normaliser_referentiel <- function(x) {
  if (!is.list(x)) return(nouveau_referentiel())
  prem <- function(v, defaut) if (is.null(v) || length(v) == 0) defaut else v[[1]]

  familles <- lapply(x, function(f) {
    fid <- as.character(prem(f$id, ""))
    if (!nzchar(fid)) return(NULL)
    services <- lapply(f$services, function(s) {
      sid <- as.character(prem(s$id, ""))
      if (!nzchar(sid)) return(NULL)
      sms <- lapply(s$sous_metiers, function(m) {
        mid <- as.character(prem(m$id, ""))
        if (!nzchar(mid)) return(NULL)
        sous_metier(mid, as.character(prem(m$nom, mid)))
      })
      sms <- Filter(Negate(is.null), sms)
      service(sid, as.character(prem(s$nom, sid)), sms)
    })
    services <- Filter(Negate(is.null), services)
    famille(fid, as.character(prem(f$nom, fid)), services)
  })
  Filter(Negate(is.null), familles)
}

# Enregistre une version du referentiel et renvoie son nom de fichier.
# Le libellé est facultatif : contrairement aux versions d'indicateurs,
# chaque modification de l'arborescence s'enregistre immediatement,
# sans étape de validation séparée - ce comportement ne change pas,
# seul ce qui se passe en dessous devient sur.
enregistrer_referentiel <- function(ref, libelle = "",
                                    auteur = Sys.getenv("USERNAME"),
                                    racine = DOSSIER_DONNEES) {
  dossier <- chemin_versions_referentiel(racine)
  if (!dir.exists(dossier)) dir.create(dossier, recursive = TRUE)

  horodatage <- format(Sys.time(), "%Y%m%d-%H%M%OS3")
  chemin <- file.path(dossier, paste0("referentiel-", horodatage, ".json"))

  contenu <- list(
    horodatage = horodatage,
    date       = format(Sys.time(), "%d/%m/%Y %H:%M:%S"),
    auteur     = if (nzchar(auteur)) auteur else "inconnu",
    libelle    = as.character(libelle),
    familles   = ref
  )
  jsonlite::write_json(contenu, chemin, auto_unbox = TRUE, pretty = TRUE)
  invisible(chemin)
}

# Les versions du referentiel, la plus recente en premier.
lister_versions_referentiel <- function(racine = DOSSIER_DONNEES) {
  vide <- data.frame(fichier = character(0), date = character(0),
                     auteur = character(0), libelle = character(0),
                     stringsAsFactors = FALSE)
  dossier <- chemin_versions_referentiel(racine)
  if (!dir.exists(dossier)) return(vide)

  fichiers <- list.files(dossier, pattern = "^referentiel-.*\\.json$",
                         full.names = TRUE)
  if (length(fichiers) == 0) return(vide)

  lignes <- lapply(fichiers, function(f) {
    x <- try(jsonlite::fromJSON(f, simplifyVector = FALSE), silent = TRUE)
    if (inherits(x, "try-error") || is.null(x$familles)) return(NULL)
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

# Relit une version precise du referentiel depuis son fichier - utile
# pour une future écran "restaurer une ancienne version de
# l'arborescence", sur le même principe que la restauration des
# indicateurs.
charger_version_referentiel <- function(chemin) {
  if (!file.exists(chemin)) return(NULL)
  x <- try(jsonlite::fromJSON(chemin, simplifyVector = FALSE), silent = TRUE)
  if (inherits(x, "try-error") || is.null(x$familles)) return(NULL)
  .normaliser_referentiel(x$familles)
}

# Le referentiel courant : la version la plus recente enregistree, ou
# un referentiel vide si aucune n'existe encore. Signature INCHANGEE
# par rapport a l'ancienne version a fichier unique : rien d'autre dans
# l'outil n'a besoin de savoir que la lecture se fait desormais a
# travers un historique.
charger_referentiel <- function(racine = DOSSIER_DONNEES) {
  l <- lister_versions_referentiel(racine)
  if (nrow(l) == 0) return(nouveau_referentiel())
  r <- charger_version_referentiel(l$fichier[1])
  if (is.null(r)) nouveau_referentiel() else r
}


## ------------------------------------------------------------------ ##
##  8. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

# Ecrit dans un dossier temporaire, jamais dans tes vraies donnees.
tester_referentiel <- function() {
  tmp <- file.path(tempdir(), paste0("ref-test-", as.integer(Sys.time())))
  ok <- 0; total <- 0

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

  cat("Identifiants\n")
  v("accents convertis",  identical(slugifier("Contrôle Fiscal"), "controle-fiscal"))
  v("espaces convertis",  identical(slugifier("SIP  Lyon"), "sip-lyon"))
  v("id valide accepte",  valider_id("controle-fiscal"))
  v("majuscule refusee",  !valider_id("Controle"))
  v("espace refuse",      !valider_id("controle fiscal"))
  v("vide refuse",        !valider_id(""))

  cat("Construction de l'arbre\n")
  ref <- nouveau_referentiel()
  v("referentiel vide", length(ref) == 0)
  ref <- ajouter_famille(ref, "sip", "SIP")
  ref <- ajouter_famille(ref, "cf", "Controle fiscal")
  v("2 familles", length(ref) == 2)
  refuse("famille en double", ajouter_famille(ref, "sip", "Autre"))
  refuse("id invalide refuse", ajouter_famille(ref, "SIP Lyon", "X"))
  refuse("libellé vide refuse", ajouter_famille(ref, "x", "  "))

  ref <- ajouter_service(ref, "sip", "lyon-nord", "SIP Lyon Nord")
  ref <- ajouter_service(ref, "sip", "lyon-sud",  "SIP Lyon Sud")
  v("2 services", length(ref[[1]]$services) == 2)
  refuse("service en double", ajouter_service(ref, "sip", "lyon-nord", "X"))
  refuse("famille inconnue", ajouter_service(ref, "zzz", "a", "A"))

  ref <- ajouter_sous_metier(ref, "sip", "lyon-nord", "assiette", "Assiette")
  ref <- ajouter_sous_metier(ref, "sip", "lyon-nord", "recouvrement", "Recouvrement")
  v("2 sous-métiers",
    length(ref[[1]]$services[[1]]$sous_metiers) == 2)

  cat("Perimetres\n")
  p <- lister_perimetres(ref)
  # lyon-nord a 2 sous-métiers -> 2 feuilles ; lyon-sud n'en a pas -> 1
  v("3 périmètres", nrow(p) == 3)
  v("le service sans sous-métier est une feuille",
    "sip__lyon-sud" %in% p$slug)
  v("le service avec sous-métiers n'en est pas une",
    !("sip__lyon-nord" %in% p$slug))
  v("libellé sans repetition du prefixe de famille",
    "SIP Lyon Nord / Assiette" %in% p$libelle)
  v("famille sans service : aucun périmètre",
    nrow(lister_perimetres(list(famille("x", "X")))) == 0)

  cat("Libelle : pas de repetition du prefixe de famille\n")
  v("SIP + SIP Caluire -> SIP Caluire (pas de doublon)",
    identical(construire_libelle("SIP", "SIP Caluire"), "SIP Caluire"))
  v("Amendes + Amendes Lyon -> Amendes Lyon (pas de doublon)",
    identical(construire_libelle("Amendes", "Amendes Lyon"), "Amendes Lyon"))
  v("SIP + Lyon 1 -> SIP / Lyon 1 (aucun prefixe partage, jointure normale)",
    identical(construire_libelle("SIP", "Lyon 1"), "SIP / Lyon 1"))
  v("SIP + SIPX -> SIP / SIPX (prefixe partiel, pas un mot complet)",
    identical(construire_libelle("SIP", "SIPX"), "SIP / SIPX"))
  v("trois niveaux, doublon seulement sur le deuxieme",
    identical(construire_libelle("SIP", "SIP Lyon", "Guichet A"),
             "SIP Lyon / Guichet A"))

  cat("Modification et suppression\n")
  ref <- renommer_service(ref, "sip", "lyon-sud", "SIP Lyon Sud renomme")
  v("service renomme",
    identical(trouver(ref[[1]]$services, "lyon-sud")$nom, "SIP Lyon Sud renomme"))
  ref2 <- supprimer_sous_metier(ref, "sip", "lyon-nord", "assiette")
  v("sous-métier supprime",
    length(ref2[[1]]$services[[1]]$sous_metiers) == 1)
  ref3 <- supprimer_famille(ref, "cf")
  v("famille supprimee", length(ref3) == 1)
  refuse("suppression inconnue", supprimer_famille(ref, "zzz"))

  cat("Chemins et annees\n")
  slug <- slug_perimetre("sip", "lyon-nord", "assiette")
  v("slug construit sur les id", identical(slug, "sip__lyon-nord__assiette"))
  v("slug sans sous-métier",
    identical(slug_perimetre("sip", "lyon-sud"), "sip__lyon-sud"))
  v("aucune année au depart", length(lister_annees(slug, tmp)) == 0)
  v("création d'année",  creer_annee(slug, "2025", tmp))
  v("création en double refusee", !creer_annee(slug, "2025", tmp))
  creer_annee(slug, "2024", tmp)
  a <- lister_annees(slug, tmp)
  v("2 années listees", length(a) == 2)
  v("la plus recente en premier", identical(a[1], "2025"))
  refuse("année invalide", creer_annee(slug, "25", tmp))
  v("dossier versions créé",
    dir.exists(chemin_versions(slug, "2025", tmp)))

  cat("Verrouillage\n")
  v("non verrouillee au depart", !annee_verrouillee(slug, "2024", tmp))
  verrouiller_annee(slug, "2024", "moi", tmp)
  v("verrouillee apres appel",   annee_verrouillee(slug, "2024", tmp))
  v("l'autre année reste libre", !annee_verrouillee(slug, "2025", tmp))
  deverrouiller_annee(slug, "2024", tmp)
  v("deverrouillee",            !annee_verrouillee(slug, "2024", tmp))
  refuse("verrou sur année inexistante", verrouiller_annee(slug, "1999", "moi", tmp))

  cat("Avertissement sur les donnees orphelines\n")
  slug_sud <- slug_perimetre("sip", "lyon-sud")
  creer_annee(slug_sud, "2025", tmp)
  msg <- avertissement_sous_metier(ref, "sip", "lyon-sud", tmp)
  v("avertissement emis si le service porte des données", nzchar(msg))
  v("aucun avertissement si le service en a déjà",
    !nzchar(avertissement_sous_metier(ref, "sip", "lyon-nord", tmp)))

  cat("Persistance et historique du referentiel\n")
  enregistrer_referentiel(ref, "version initiale", "moi", tmp)
  relu <- charger_referentiel(tmp)
  v("referentiel relu",        length(relu) == 2)
  v("services conservés",      length(relu[[1]]$services) == 2)
  v("sous-métiers conservés",
    length(relu[[1]]$services[[1]]$sous_metiers) == 2)
  v("libellés conservés",
    identical(relu[[1]]$services[[1]]$nom, "SIP Lyon Nord"))
  v("périmètres identiques apres relecture",
    identical(lister_perimetres(relu)$slug, lister_perimetres(ref)$slug))

  Sys.sleep(0.01)   # l'horodatage descend a la milliseconde : inutile
                    # d'attendre une seconde entière entre deux versions
  ref2 <- supprimer_famille(ref, "cf")
  enregistrer_referentiel(ref2, "suppression de cf", "moi", tmp)
  l <- lister_versions_referentiel(tmp)
  v("2 versions enregistrees", nrow(l) == 2)
  v("la plus recente en premier", identical(l$libelle[1], "suppression de cf"))
  v("l'ancienne version reste lisible",
    length(charger_version_referentiel(l$fichier[2])) == 2)
  v("charger_referentiel lit la plus recente (cf a disparu)",
    length(charger_referentiel(tmp)) == 1)

  v("fichier absent -> referentiel vide",
    length(charger_referentiel(file.path(tmp, "nexiste-pas"))) == 0)
  v("aucune version -> listing vide",
    nrow(lister_versions_referentiel(file.path(tmp, "nexiste-pas"))) == 0)

  mauvais <- file.path(chemin_versions_referentiel(tmp),
                       "referentiel-99999999-999999.json")
  writeLines("pas du json", mauvais)
  v("fichier casse ignore par le listing", nrow(lister_versions_referentiel(tmp)) == 2)
  v("fichier casse -> NULL au chargement direct",
    is.null(charger_version_referentiel(mauvais)))

  unlink(tmp, recursive = TRUE)
  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
