# =====================================================================
#  Annees_V4.R  --  le parametrage d'un périmètre, année par année
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier.
#
#  Chargement (dans cet ordre, les trois autres modules sont requis) :
#      source("Moteur_V4.R")
#      source("Historique_V4.R")
#      source("Referentiel_V4.R")
#      source("Annees_V4.R")
#  Verification :  tester_annees()
#
#  CE QUE FAIT CE MODULE
#  Il fait le lien entre l'arborescence (Referentiel) et les versions
#  enregistrees (Historique). Chaque couple périmètre + année a son
#  propre dossier de versions, donc son propre parametrage : les
#  indicateurs de 2024 peuvent differer de ceux de 2025, et c'est
#  voulu - une definition d'indicateur change avec les années.
#
#  Il fournit aussi la SERIE d'un indicateur sur plusieurs années,
#  matière première du graphique d'evolution.
#
#  CHOIX STRUCTURANT : la serie est batie sur les VALEURS DE BASE, pas
#  sur les valeurs simulees. Une evolution pluriannuelle decrit ce qui
#  s'est passe, pas ce qu'on imagine ; les curseurs restent un outil de
#  projection sur l'année en cours. Les valeurs de base sont d'ailleurs
#  les seules a être enregistrees, puisqu'elles font partie de la
#  configuration.
# =====================================================================


## ------------------------------------------------------------------ ##
##  1. LE PARAMETRAGE D'UNE ANNEE                                      ##
## ------------------------------------------------------------------ ##

# La version la plus récente enregistrée pour un périmètre et une
# année, ou NULL s'il n'y en a aucune.
#
# PERFORMANCE : cette fonction est appelée partout et en cascade (une
# fois par année, par indicateur, par service...). Elle passait par
# lister_versions(), qui OUVRE ET PARSE TOUS les fichiers JSON du
# dossier pour construire le tableau de l'onglet Historique - avec 30
# versions par année, chaque appel lisait 30 fichiers pour n'en garder
# qu'un.
#
# Or le nom de fichier suffit à trouver le plus récent : l'horodatage
# compact (AAAAMMJJ-HHMMSS.mmm) se trie alphabétiquement dans l'ordre
# chronologique - c'est exactement pour ça qu'il a été choisi (voir
# enregistrer_version, Historique_V4.R). On trie donc les NOMS, et on ne
# parse que le premier. S'il est illisible (fichier tronqué, édité à la
# main), on recule au suivant : même résultat que lister_versions(),
# qui ignorait déjà les fichiers cassés. On ne s'en remet pas à l'ordre
# du système de fichiers, qui varie d'une machine à l'autre.
config_annee <- function(slug, annee, racine = DOSSIER_DONNEES) {
  d <- chemin_versions(slug, annee, racine)
  if (!dir.exists(d)) return(NULL)
  fichiers <- list.files(d, pattern = "^config-.*\\.json$", full.names = TRUE)
  if (length(fichiers) == 0) return(NULL)
  fichiers <- fichiers[order(basename(fichiers), decreasing = TRUE)]
  for (f in fichiers) {
    cfg <- charger_version(f)
    if (!is.null(cfg)) return(cfg)
  }
  NULL
}

# Enregistre une version pour un périmètre et une année.
# Refuse si l'année est verrouillee : c'est le point de contrôle
# unique du verrou côté donnees. L'interface le verifiera aussi pour
# griser ses boutons, mais la règle doit exister ici - une règle qui
# ne vit que dans l'interface finit par être contournee.
enregistrer_annee <- function(slug, annee, config, libelle = "",
                              auteur = Sys.getenv("USERNAME"),
                              racine = DOSSIER_DONNEES) {
  if (annee_verrouillee(slug, annee, racine)) {
    stop("Cette année est verrouillée : elle ne peut plus être modifiée.",
         call. = FALSE)
  }
  d <- chemin_versions(slug, annee, racine)
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  enregistrer_version(config, libelle, auteur, dossier = d)
}

# Recopie le parametrage d'une année vers une autre.
# Sert a demarrer une nouvelle année : on repart des indicateurs de
# l'année précédente plutot que de tout resaisir. Les valeurs de base
# sont recopiees telles quelles, a l'utilisateur de les actualiser.
reprendre_annee <- function(slug, annee_source, annee_cible,
                            auteur = Sys.getenv("USERNAME"),
                            racine = DOSSIER_DONNEES) {
  cfg <- config_annee(slug, annee_source, racine)
  if (is.null(cfg)) {
    stop("L'année source ne contient aucun paramétrage.", call. = FALSE)
  }
  creer_annee(slug, annee_cible, racine)
  enregistrer_annee(slug, annee_cible, cfg,
                    paste0("reprise du parametrage de ", annee_source),
                    auteur, racine)
}

# Années d'un périmètre qui contiennent effectivement un parametrage.
# Un dossier d'année créé puis jamais renseigné n'a rien à faire dans
# un graphique d'evolution.
annees_renseignees <- function(slug, racine = DOSSIER_DONNEES) {
  a <- lister_annees(slug, racine)
  if (length(a) == 0) return(character(0))
  Filter(function(x) !is.null(config_annee(slug, x, racine)), a)
}


# Renomme une année : corrige un millesime mal saisi sans perdre les
# versions déjà enregistrees. Refuse sur une année verrouillee, sur une
# cible déjà existante, ou sur un format invalide - les mêmes garde-fous
# que la creation.
renommer_annee <- function(slug, ancienne, nouvelle, racine = DOSSIER_DONNEES) {
  if (!grepl("^[0-9]{4}$", as.character(nouvelle))) {
    stop("Année invalide : quatre chiffres attendus.", call. = FALSE)
  }
  if (identical(as.character(ancienne), as.character(nouvelle))) {
    stop("La nouvelle année doit être différente de l'ancienne.", call. = FALSE)
  }
  if (annee_verrouillee(slug, ancienne, racine)) {
    stop("Cette année est verrouillée : la déverrouiller avant de la renommer.",
         call. = FALSE)
  }
  p_anc  <- chemin_perimetre(slug, ancienne, racine)
  p_nouv <- chemin_perimetre(slug, nouvelle, racine)
  if (!dir.exists(p_anc))  stop("Cette année n'existe pas.", call. = FALSE)
  if (dir.exists(p_nouv))  stop("Cette année existe déjà.", call. = FALSE)
  if (!file.rename(p_anc, p_nouv)) stop("Le renommage a échoué.", call. = FALSE)
  invisible(TRUE)
}

# Supprime une année ET TOUTES SES VERSIONS. Contrairement a la
# suppression d'une famille ou d'un service, qui ne fait que retirer une
# entree de l'arborescence en laissant les donnees intactes, ceci EFFACE
# reellement les fichiers. Refuse sur une année verrouillee - le verrou
# protege aussi contre cette action, la plus destructrice du module.
supprimer_annee <- function(slug, annee, racine = DOSSIER_DONNEES) {
  if (annee_verrouillee(slug, annee, racine)) {
    stop("Cette année est verrouillée : la déverrouiller avant de la supprimer.",
         call. = FALSE)
  }
  p <- chemin_perimetre(slug, annee, racine)
  if (!dir.exists(p)) stop("Cette année n'existe pas.", call. = FALSE)
  unlink(p, recursive = TRUE)
  invisible(TRUE)
}


## ------------------------------------------------------------------ ##
##  2. LES SERIES PLURIANNUELLES                                       ##
## ------------------------------------------------------------------ ##

# Tous les indicateurs rencontres sur les années renseignees d'un
# périmètre, avec le nombre d'années ou chacun apparait.
#
# Le parametrage evoluant d'une année a l'autre, un indicateur peut
# n'exister que sur une partie de la période. On le signale plutot que
# de le masquer : c'est a l'utilisateur de juger si une serie de deux
# points sur cinq années l'interesse.
indicateurs_disponibles <- function(slug, racine = DOSSIER_DONNEES) {
  vide <- data.frame(id = character(0), nom = character(0),
                     couleur = character(0), graphe_evolution = logical(0),
                     nb_annees = integer(0), stringsAsFactors = FALSE)
  annees <- annees_renseignees(slug, racine)
  if (length(annees) == 0) return(vide)

  vus <- list()
  for (a in annees) {
    cfg <- config_annee(slug, a, racine)
    if (is.null(cfg)) next
    for (i in cfg) {
      if (is.null(vus[[i$id]])) {
        # Le libellé, la couleur ET le choix d'affichage en evolution
        # retenus sont ceux de l'année la plus recente : annees_renseignees
        # trie en decroissant, donc le premier passage ici est toujours
        # le plus recent - même logique que pour les deux autres champs.
        vus[[i$id]] <- list(nom = i$nom, couleur = couleur_valide(i$couleur),
                            graphe_evolution = isTRUE(i$graphe_evolution), n = 1L)
      } else {
        vus[[i$id]]$n <- vus[[i$id]]$n + 1L
      }
    }
  }
  if (length(vus) == 0) return(vide)

  data.frame(
    id        = names(vus),
    nom       = vapply(vus, function(x) x$nom, character(1)),
    couleur   = vapply(vus, function(x) x$couleur, character(1)),
    graphe_evolution = vapply(vus, function(x) x$graphe_evolution, logical(1)),
    nb_annees = vapply(vus, function(x) x$n, integer(1)),
    stringsAsFactors = FALSE, row.names = NULL)
}

# La serie d'un indicateur sur toutes les années renseignees.
# Renvoie un data.frame année / valeur, trie par année croissante -
# l'ordre naturel de lecture d'une evolution.
#
# La valeur est celle du CALCUL appliqué aux valeurs de base de
# l'année : pour une mesure, sa valeur de base ; pour un indicateur
# calcule, le resultat de sa formule. Une année ou l'indicateur
# n'existe pas donne NA, ce qui produit une rupture visible dans le
# graphique plutot qu'une ligne droite trompeuse entre deux points
# eloignes.
serie_indicateur <- function(slug, id, racine = DOSSIER_DONNEES,
                             annee_debut = NULL, annee_fin = NULL) {
  vide <- data.frame(annee = character(0), valeur = numeric(0),
                     stringsAsFactors = FALSE)
  annees <- annees_renseignees(slug, racine)
  if (length(annees) == 0) return(vide)
  annees <- sort(annees)

  # Plage facultative : comparaison en entier, pas en chaîne, pour
  # rester correcte quelle que soit l'année (pas de piege sur un futur
  # millesime a 5 chiffres).
  if (!is.null(annee_debut)) {
    annees <- annees[as.integer(annees) >= as.integer(annee_debut)]
  }
  if (!is.null(annee_fin)) {
    annees <- annees[as.integer(annees) <= as.integer(annee_fin)]
  }
  if (length(annees) == 0) return(vide)

  valeurs <- vapply(annees, function(a) {
    cfg <- config_annee(slug, a, racine)
    if (is.null(cfg)) return(NA_real_)
    ids <- vapply(cfg, function(i) i$id, character(1))
    if (!(id %in% ids)) return(NA_real_)
    v <- calculer_tout(cfg, valeurs_de_base(cfg))
    x <- as.numeric(v[[id]])
    if (is.null(x) || length(x) != 1 || !is.finite(x)) NA_real_ else x
  }, numeric(1))

  data.frame(annee = annees, valeur = as.numeric(valeurs),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Series de plusieurs indicateurs, empilees dans un seul data.frame
# année / id / nom / valeur - la forme attendue par ggplot pour tracer
# une courbe par indicateur.
series_indicateurs <- function(slug, ids, racine = DOSSIER_DONNEES,
                               annee_debut = NULL, annee_fin = NULL) {
  vide <- data.frame(annee = character(0), id = character(0),
                     nom = character(0), valeur = numeric(0),
                     stringsAsFactors = FALSE)
  ids <- as.character(unlist(ids))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  if (length(ids) == 0) return(vide)

  dispo <- indicateurs_disponibles(slug, racine)
  nom_de <- function(x) {
    k <- which(dispo$id == x)
    if (length(k) == 0) x else dispo$nom[k[1]]
  }

  morceaux <- lapply(ids, function(x) {
    s <- serie_indicateur(slug, x, racine, annee_debut, annee_fin)
    if (nrow(s) == 0) return(NULL)
    data.frame(annee = s$annee, id = x, nom = nom_de(x),
               valeur = s$valeur, stringsAsFactors = FALSE)
  })
  morceaux <- Filter(Negate(is.null), morceaux)
  if (length(morceaux) == 0) return(vide)
  do.call(rbind, morceaux)
}

# Variation d'un indicateur entre la première et la dernière année
# renseignee, en valeur et en pourcentage.
#
# Renvoie NA plutot qu'un chiffre douteux quand la comparaison n'a pas
# de sens : moins de deux points, ou valeur de depart nulle. Même
# principe que la division par zero dans le moteur - une valeur
# manquante se voit, une valeur fausse se propage.
evolution_resumee <- function(slug, id, racine = DOSSIER_DONNEES,
                              annee_debut = NULL, annee_fin = NULL) {
  s <- serie_indicateur(slug, id, racine, annee_debut, annee_fin)
  s <- s[is.finite(s$valeur), , drop = FALSE]
  if (nrow(s) < 2) {
    return(list(debut = NA_character_, fin = NA_character_,
                valeur_debut = NA_real_, valeur_fin = NA_real_,
                ecart = NA_real_, evolution_pct = NA_real_))
  }
  vd <- s$valeur[1]
  vf <- s$valeur[nrow(s)]
  list(
    debut         = s$annee[1],
    fin           = s$annee[nrow(s)],
    valeur_debut  = vd,
    valeur_fin    = vf,
    ecart         = vf - vd,
    evolution_pct = if (vd == 0) NA_real_ else 100 * (vf - vd) / vd
  )
}


## ------------------------------------------------------------------ ##
##  3. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

# Ecrit dans un dossier temporaire, jamais dans tes vraies donnees.
# Necessite Moteur, Historique et Referentiel charges.
tester_annees <- function() {
  tmp <- file.path(tempdir(), paste0("annees-test-", as.integer(Sys.time())))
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

  slug <- slug_perimetre("sip", "lyon-nord", "assiette")

  # Parametrages differents selon l'année : c'est le cas normal, une
  # definition d'indicateur evolue.
  cfg_2023 <- list(
    mesure("pec", "PEC nettes", 1000),
    mesure("etp", "Effectif", 10),
    calcul("prod", "PEC par ETP",
           list(terme_indicateur("pec"), terme_indicateur("etp")), c("div"))
  )
  cfg_2024 <- list(
    mesure("pec", "PEC nettes", 1200),
    mesure("etp", "Effectif", 10),
    calcul("prod", "PEC par ETP",
           list(terme_indicateur("pec"), terme_indicateur("etp")), c("div"))
  )
  # En 2025 un indicateur apparait, un autre garde son id mais change
  # de libellé : les deux cas doivent être geres.
  cfg_2025 <- list(
    mesure("pec", "PEC nettes ICAM", 1500),
    mesure("etp", "Effectif", 12),
    mesure("recl", "Reclamations", 40),
    calcul("prod", "PEC par ETP",
           list(terme_indicateur("pec"), terme_indicateur("etp")), c("div"))
  )

  cat("Enregistrement et relecture par annee\n")
  for (a in c("2023", "2024", "2025")) creer_annee(slug, a, tmp)
  enregistrer_annee(slug, "2023", cfg_2023, "initial", "moi", tmp)
  enregistrer_annee(slug, "2024", cfg_2024, "initial", "moi", tmp)
  enregistrer_annee(slug, "2025", cfg_2025, "ajout reclamations", "moi", tmp)

  v("2023 relue",            !is.null(config_annee(slug, "2023", tmp)))
  v("3 indicateurs en 2023", length(config_annee(slug, "2023", tmp)) == 3)
  v("4 indicateurs en 2025", length(config_annee(slug, "2025", tmp)) == 4)
  v("année vide -> NULL",    is.null(config_annee(slug, "1999", tmp)))

  cat("Les annees sont independantes\n")
  c23 <- config_annee(slug, "2023", tmp)
  c25 <- config_annee(slug, "2025", tmp)
  v("valeur de base propre a 2023", identical(c23[[1]]$valeur, 1000))
  v("valeur de base propre a 2025", identical(c25[[1]]$valeur, 1500))
  v("libellé mis a jour en 2025",   identical(c25[[1]]$nom, "PEC nettes ICAM"))

  cat("Version la plus recente\n")
  Sys.sleep(0.01)   # l'horodatage des versions descend à la milliseconde
  cfg_2025b <- cfg_2025
  cfg_2025b[[1]]$valeur <- 1600
  enregistrer_annee(slug, "2025", cfg_2025b, "correction", "moi", tmp)
  v("c'est la dernière version qui est relue",
    identical(config_annee(slug, "2025", tmp)[[1]]$valeur, 1600))
  v("2 versions dans le dossier",
    nrow(lister_versions(chemin_versions(slug, "2025", tmp))) == 2)

  # config_annee() ne lit plus que le fichier le plus récent : vérifier
  # qu'elle recule bien au précédent s'il est illisible, et qu'une
  # version suffixée (deux enregistrements dans la même milliseconde)
  # est bien vue comme la plus récente.
  d25 <- chemin_versions(slug, "2025", tmp)
  casse <- file.path(d25, "config-99991231-235959.999.json")
  writeLines("{ tronqué", casse)
  v("dernier fichier illisible -> la version précédente est relue",
    identical(config_annee(slug, "2025", tmp)[[1]]$valeur, 1600))
  unlink(casse)
  base_nom <- sub("\\.json$", "", basename(sort(list.files(d25))[2]))
  cfg_suffixe <- cfg_2025b
  cfg_suffixe[[1]]$valeur <- 1700
  jsonlite::write_json(list(indicateurs = cfg_suffixe),
                       file.path(d25, paste0(base_nom, "_2.json")),
                       auto_unbox = TRUE, digits = NA)
  v("version suffixée _2 vue comme la plus récente",
    identical(config_annee(slug, "2025", tmp)[[1]]$valeur, 1700))
  unlink(file.path(d25, paste0(base_nom, "_2.json")))

  cat("Verrouillage\n")
  verrouiller_annee(slug, "2023", "moi", tmp)
  refuse("enregistrement refuse sur année verrouillee",
         enregistrer_annee(slug, "2023", cfg_2023, "x", "moi", tmp))
  v("l'année verrouillee reste lisible",
    !is.null(config_annee(slug, "2023", tmp)))
  deverrouiller_annee(slug, "2023", tmp)
  v("enregistrement possible apres deverrouillage",
    !inherits(try(enregistrer_annee(slug, "2023", cfg_2023, "y", "moi", tmp),
                  silent = TRUE), "try-error"))

  cat("Annees renseignees\n")
  creer_annee(slug, "2026", tmp)   # créée mais jamais renseignée
  v("4 dossiers d'années",   length(lister_annees(slug, tmp)) == 4)
  v("3 années renseignees",  length(annees_renseignees(slug, tmp)) == 3)
  v("2026 exclue",           !("2026" %in% annees_renseignees(slug, tmp)))

  cat("Indicateurs disponibles\n")
  d <- indicateurs_disponibles(slug, tmp)
  v("4 indicateurs distincts", nrow(d) == 4)
  v("pec present les 3 années",
    d$nb_annees[d$id == "pec"] == 3)
  v("recl present une seule année",
    d$nb_annees[d$id == "recl"] == 1)
  v("libellé le plus recent retenu",
    identical(d$nom[d$id == "pec"], "PEC nettes ICAM"))
  v("couleur présente et valide",
    "couleur" %in% names(d) && all(grepl("^#[0-9A-Fa-f]{3,6}$", d$couleur)))

  cat("Colonne graphe_evolution : le plus recent l'emporte\n")
  slug_ge <- slug_perimetre("sip", "test-graphe-evolution")
  creer_annee(slug_ge, "2023", tmp)
  creer_annee(slug_ge, "2024", tmp)
  enregistrer_annee(slug_ge, "2023",
                    list(mesure("x", "X", 1, graphe_evolution = FALSE)), "i", "m", tmp)
  enregistrer_annee(slug_ge, "2024",
                    list(mesure("x", "X", 2, graphe_evolution = TRUE)), "i", "m", tmp)
  d_ge <- indicateurs_disponibles(slug_ge, tmp)
  v("graphe_evolution de l'année la plus recente retenu (TRUE)",
    isTRUE(d_ge$graphe_evolution[d_ge$id == "x"]))

  cat("Series pluriannuelles\n")
  s <- serie_indicateur(slug, "pec", tmp)
  v("3 points",                 nrow(s) == 3)
  v("trie par année croissante", identical(s$annee, c("2023", "2024", "2025")))
  v("valeurs de base reprises",  identical(s$valeur, c(1000, 1200, 1600)))

  sp <- serie_indicateur(slug, "prod", tmp)
  # 1000/10 = 100 ; 1200/10 = 120 ; 1600/12 = 133.33
  v("indicateur calcule : première valeur", abs(sp$valeur[1] - 100) < 1e-9)
  v("indicateur calcule : dernière valeur",
    abs(sp$valeur[3] - 1600 / 12) < 1e-9)

  sr <- serie_indicateur(slug, "recl", tmp)
  v("années sans l'indicateur donnent NA",
    is.na(sr$valeur[1]) && is.na(sr$valeur[2]) && sr$valeur[3] == 40)
  v("indicateur inconnu : que des NA",
    all(is.na(serie_indicateur(slug, "zzz", tmp)$valeur)))

  m <- series_indicateurs(slug, c("pec", "etp"), tmp)
  v("2 series empilees = 6 lignes", nrow(m) == 6)
  v("colonne nom renseignee",       all(nzchar(m$nom)))
  v("liste vide -> tableau vide",   nrow(series_indicateurs(slug, character(0), tmp)) == 0)

  cat("Evolution resumee\n")
  e <- evolution_resumee(slug, "pec", tmp)
  v("année de depart", identical(e$debut, "2023"))
  v("ecart calcule",   abs(e$ecart - 600) < 1e-9)
  v("evolution en %",  abs(e$evolution_pct - 60) < 1e-9)
  e2 <- evolution_resumee(slug, "recl", tmp)
  v("un seul point -> NA", is.na(e2$evolution_pct))

  cat("Plage d'annees (debut / fin)\n")
  sp <- serie_indicateur(slug, "pec", tmp, annee_debut = "2024")
  v("debut seul : 2 points", nrow(sp) == 2)
  v("années correctes", identical(sp$annee, c("2024", "2025")))
  v("valeurs correctes", identical(sp$valeur, c(1200, 1600)))

  sf <- serie_indicateur(slug, "pec", tmp, annee_fin = "2024")
  v("fin seule : 2 points", nrow(sf) == 2)
  v("années correctes", identical(sf$annee, c("2023", "2024")))

  sdf <- serie_indicateur(slug, "pec", tmp, annee_debut = "2024", annee_fin = "2024")
  v("debut et fin identiques : 1 point", nrow(sdf) == 1 && sdf$valeur[1] == 1200)

  v("plage vide si debut apres fin",
    nrow(serie_indicateur(slug, "pec", tmp, annee_debut = "2025", annee_fin = "2023")) == 0)

  mp <- series_indicateurs(slug, c("pec", "etp"), tmp, annee_debut = "2024")
  v("series multiples avec plage : 2 x 2 = 4 lignes", nrow(mp) == 4)

  ep <- evolution_resumee(slug, "pec", tmp, annee_debut = "2024")
  v("evolution resumee respecte la plage : debut 2024", identical(ep$debut, "2024"))
  v("valeur de depart dans la plage", ep$valeur_debut == 1200)
  v("ecart dans la plage (1600-1200=400)", abs(ep$ecart - 400) < 1e-9)

  cat("Reprise d'une annee\n")
  reprendre_annee(slug, "2025", "2027", "moi", tmp)
  v("année 2027 créée",       "2027" %in% lister_annees(slug, tmp))
  v("parametrage recopie",    length(config_annee(slug, "2027", tmp)) == 4)
  v("valeurs de base reprises telles quelles",
    identical(config_annee(slug, "2027", tmp)[[1]]$valeur, 1600))
  refuse("reprise d'une année vide", reprendre_annee(slug, "2026", "2028", "moi", tmp))

  cat("Perimetres independants\n")
  autre <- slug_perimetre("sip", "lyon-sud")
  v("aucune année sur un autre périmètre",
    length(annees_renseignees(autre, tmp)) == 0)
  v("aucun indicateur sur un autre périmètre",
    nrow(indicateurs_disponibles(autre, tmp)) == 0)

  cat("Renommage et suppression d'une annee\n")
  slug_r <- slug_perimetre("sip", "test-renommage")
  creer_annee(slug_r, "2029", tmp)
  refuse("renommage vers année invalide", renommer_annee(slug_r, "2029", "29", tmp))
  refuse("renommage vers même année", renommer_annee(slug_r, "2029", "2029", tmp))
  renommer_annee(slug_r, "2029", "2030", tmp)
  v("année renommee",          "2030" %in% lister_annees(slug_r, tmp))
  v("ancienne année disparue", !("2029" %in% lister_annees(slug_r, tmp)))
  creer_annee(slug_r, "2031", tmp)
  refuse("renommage vers année existante", renommer_annee(slug_r, "2030", "2031", tmp))
  verrouiller_annee(slug_r, "2030", "moi", tmp)
  refuse("renommage d'une année verrouillee", renommer_annee(slug_r, "2030", "2032", tmp))
  refuse("suppression d'une année verrouillee", supprimer_annee(slug_r, "2030", tmp))
  deverrouiller_annee(slug_r, "2030", tmp)
  supprimer_annee(slug_r, "2030", tmp)
  v("année supprimee", !("2030" %in% lister_annees(slug_r, tmp)))
  refuse("suppression d'une année inexistante", supprimer_annee(slug_r, "1999", tmp))

  unlink(tmp, recursive = TRUE)
  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
