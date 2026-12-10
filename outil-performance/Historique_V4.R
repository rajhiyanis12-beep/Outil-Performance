# =====================================================================
#  Historique_V4.R  --  sauvegarde explicite et versionnee
# ---------------------------------------------------------------------
#  Même règle que le moteur : AUCUNE ligne de Shiny ici.
#
#  Chargement   :  source("Historique_V4.R")
#  Verification :  tester_historique()
#
#  Principe retenu : chaque enregistrement crée un NOUVEAU fichier
#  horodaté, on n'écrase jamais rien. Restaurer une version ancienne
#  crée elle-même une nouvelle version. Conséquence : l'historique ne
#  perd jamais d'information, et une fausse manoeuvre est toujours
#  rattrapable. C'est le comportement qu'on attend d'un outil dont les
#  règles de calcul peuvent être auditees.
# =====================================================================

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop('Paquet manquant. install.packages("jsonlite")', call. = FALSE)
}

# Dossier ou vivent les versions, relatif au repertoire de travail.
# Cree a la première sauvegarde.
DOSSIER_VERSIONS <- "versions"


## ------------------------------------------------------------------ ##
##  Ecriture                                                           ##
## ------------------------------------------------------------------ ##

# Enregistre une version et renvoie son nom de fichier (invisible).
#   config   la liste d'indicateurs
#   libellé  ce que l'utilisateur a tape pour decrire son changement
#   auteur   par defaut, l'identifiant Windows de la session
#
# Le nom de fichier porte l'horodatage à la milliseconde, comme pour le
# référentiel, les utilisateurs et les directions. À la seconde près,
# deux enregistrements rapprochés tombaient sur le même nom de fichier
# et le second écrasait le premier sans prévenir, ce qui contredisait
# la règle « on n'écrase jamais ». Le tri alphabétique des fichiers
# reste aussi le tri chronologique : c'est pour ça que ce format est
# compact (AAAAMMJJ-HHMMSS.mmm) alors que le champ "date" à l'intérieur
# du fichier est lisible. Deux formats, deux usages : la machine trie,
# l'humain lit.
enregistrer_version <- function(config, libelle = "",
                                auteur = Sys.getenv("USERNAME"),
                                dossier = DOSSIER_VERSIONS) {
  if (!is.list(config) || length(config) == 0) {
    stop("Configuration vide : rien à enregistrer.", call. = FALSE)
  }
  if (!dir.exists(dossier)) dir.create(dossier, recursive = TRUE)

  horodatage <- format(Sys.time(), "%Y%m%d-%H%M%OS3")
  chemin <- file.path(dossier, paste0("config-", horodatage, ".json"))
  # Filet de sécurité si deux enregistrements tombent dans la même
  # milliseconde : on suffixe plutôt que d'écraser. "_" et non "-" parce
  # que "_" se trie APRÈS "." : la version suffixée reste bien classée
  # comme la plus récente.
  k <- 1L
  while (file.exists(chemin)) {
    k <- k + 1L
    chemin <- file.path(dossier, paste0("config-", horodatage, "_", k, ".json"))
  }

  contenu <- list(
    horodatage  = horodatage,
    date        = format(Sys.time(), "%d/%m/%Y %H:%M"),
    auteur      = if (nzchar(auteur)) auteur else "inconnu",
    libelle     = as.character(libelle),
    nb          = length(config),
    indicateurs = config
  )

  # auto_unbox = TRUE écrit "saisie" et non ["saisie"]. Sans lui, chaque
  # champ revient sous forme de liste a la relecture et identical()
  # echoue partout. C'est LE piege du JSON avec R.
  #
  # Revers de la medaille : un VECTEUR d'un seul element est lui aussi
  # écrit sans crochets. Un indicateur avec une seule opération revient
  # donc comme une chaîne simple et non comme une liste - d'ou les
  # unlist() systematiques a la relecture, ci-dessous.
  jsonlite::write_json(contenu, chemin, auto_unbox = TRUE, pretty = TRUE,
                       digits = NA)
  invisible(chemin)
}


## ------------------------------------------------------------------ ##
##  Lecture                                                            ##
## ------------------------------------------------------------------ ##

# Liste les versions disponibles, la plus recente en premier.
# Renvoie un data.frame pret a afficher dans un tableau.
lister_versions <- function(dossier = DOSSIER_VERSIONS) {
  vide <- data.frame(fichier = character(0), date = character(0),
                     auteur = character(0), libelle = character(0),
                     nb = integer(0), stringsAsFactors = FALSE)
  if (!dir.exists(dossier)) return(vide)

  fichiers <- list.files(dossier, pattern = "^config-.*\\.json$",
                         full.names = TRUE)
  if (length(fichiers) == 0) return(vide)

  lignes <- lapply(fichiers, function(f) {
    # try() sur chaque fichier : un JSON corrompu ne doit pas empecher
    # d'afficher les autres versions. On l'ignore, on ne plante pas.
    x <- try(jsonlite::fromJSON(f, simplifyVector = FALSE), silent = TRUE)
    if (inherits(x, "try-error") || is.null(x$indicateurs)) return(NULL)
    data.frame(
      fichier = f,
      date    = if (is.null(x$date))    "" else as.character(x$date[[1]]),
      auteur  = if (is.null(x$auteur))  "" else as.character(x$auteur[[1]]),
      libelle = if (is.null(x$libelle)) "" else as.character(x$libelle[[1]]),
      nb      = length(x$indicateurs),
      stringsAsFactors = FALSE)
  })
  lignes <- Filter(Negate(is.null), lignes)
  if (length(lignes) == 0) return(vide)

  d <- do.call(rbind, lignes)
  d[order(basename(d$fichier), decreasing = TRUE), , drop = FALSE]
}


# Remet un indicateur relu dans un format sûr : chaque champ récupère
# une valeur par defaut s'il manque, et les listes a un element sont
# ramenees a une valeur simple.
#
# Un fichier relu n'est JAMAIS fiable : il a pu être édité à la main,
# écrit par une version antérieure de l'outil, ou tronqué. On vérifie
# donc champ par champ avant de s'en servir.
normaliser_indicateur <- function(x) {
  if (!is.list(x) || is.null(x$id) || is.null(x$type)) return(NULL)
  prem <- function(v, defaut) if (is.null(v) || length(v) == 0) defaut else v[[1]]

  type <- as.character(prem(x$type, "saisie"))
  base <- list(
    id   = as.character(prem(x$id, "")),
    nom  = as.character(prem(x$nom, "Sans libelle")),
    type = if (identical(type, "calcule")) "calcule" else "saisie"
  )
  if (!nzchar(base$id)) return(NULL)

  # --- Champs d'affichage, absents des versions anterieures ---------
  base$couleur <- couleur_valide(prem(x$couleur, "#17548C"))
  # Absents des versions enregistrees avant l'ajout de ces deux
  # réglages : FALSE par defaut, comme a la creation d'un indicateur -
  # rien ne s'affichait automatiquement nulle part avant cette
  # fonctionnalite, donc ce n'est pas une perte par rapport a avant.
  base$graphe_simulation <- isTRUE(prem(x$graphe_simulation, FALSE))
  base$graphe_evolution  <- isTRUE(prem(x$graphe_evolution, FALSE))
  # Même logique : absents avant leur ajout, ils reviennent au
  # comportement d'avant - glissiere affichee, pas calcule
  # automatiquement (NA).
  base$curseur_slider <- isTRUE(prem(x$curseur_slider, TRUE))
  pas_lu <- suppressWarnings(as.numeric(prem(x$curseur_pas, NA)))
  base$curseur_pas <- if (is.finite(pas_lu) && pas_lu > 0) pas_lu else NA_real_

  if (identical(base$type, "saisie")) {
    base$valeur <- as.numeric(prem(x$valeur, 0))
    if (!is.finite(base$valeur)) base$valeur <- 0
    # Absent des versions enregistrees avant l'ajout de cette option :
    # TRUE par defaut, exactement le comportement d'avant sa creation
    # (toute mesure avait un curseur, sans exception possible).
    base$curseur_actif <- isTRUE(prem(x$curseur_actif, TRUE))
    return(base)
  }

  # --- Format courant : une chaîne de termes ------------------------
  if (!is.null(x$termes) && is.list(x$termes) && length(x$termes) >= 2) {
    termes <- lapply(x$termes, function(t) {
      genre <- as.character(prem(t$genre, "indicateur"))
      if (identical(genre, "constante")) {
        list(genre = "constante", valeur = as.numeric(prem(t$valeur, 0)))
      } else {
        list(genre = "indicateur", id = as.character(prem(t$id, "")))
      }
    })
    # unlist et non vapply : une operation seule revient comme une
    # chaîne simple, que vapply parcourrait caractère par caractère.
    ops <- as.character(unlist(x$operations))
    if (length(ops) != length(termes) - 1) return(NULL)
    base$termes     <- termes
    base$operations <- ops
    base$pilotable  <- isTRUE(prem(x$pilotable, FALSE))
    return(base)
  }

  # --- Ancien format (op_a / operation / op_b / post / coef) --------
  # Converti a la volee, pour que les versions enregistrees avant le
  # passage aux chaînes de termes restent lisibles.
  if (!is.null(x$op_a) && !is.null(x$op_b)) {
    termes <- list(
      list(genre = "indicateur", id = as.character(prem(x$op_a, ""))),
      list(genre = "indicateur", id = as.character(prem(x$op_b, "")))
    )
    ops  <- as.character(prem(x$operation, "div"))
    post <- as.character(prem(x$post, "aucun"))
    if (!identical(post, "aucun")) {
      termes[[length(termes) + 1]] <- list(genre = "constante",
                                           valeur = as.numeric(prem(x$coef, 1)))
      ops <- c(ops, post)
    }
    base$termes     <- termes
    base$operations <- ops
    base$pilotable  <- FALSE
    return(base)
  }

  NULL
}


# Relit une version et renvoie la liste d'indicateurs, ou NULL si echec.
charger_version <- function(chemin) {
  if (!file.exists(chemin)) return(NULL)
  x <- try(jsonlite::fromJSON(chemin, simplifyVector = FALSE), silent = TRUE)
  if (inherits(x, "try-error")) return(NULL)
  inds <- x$indicateurs
  if (is.null(inds) || !is.list(inds) || length(inds) == 0) return(NULL)

  propre <- lapply(inds, normaliser_indicateur)
  propre <- Filter(Negate(is.null), propre)
  if (length(propre) == 0) return(NULL)
  propre
}


## ------------------------------------------------------------------ ##
##  Comparaison de deux versions                                       ##
## ------------------------------------------------------------------ ##

# Décrit en français ce qui sépare deux configurations. Sert à montrer
# à l'utilisateur ce qu'une restauration va changer AVANT qu'il valide.
#
# Un outil qui prévient de ce qu'il s'apprête à faire vaut mieux qu'un
# outil qui le fait bien mais en silence.
comparer_configs <- function(avant, apres) {
  ids_av <- if (length(avant) == 0) character(0)
            else vapply(avant, function(i) i$id, character(1))
  ids_ap <- if (length(apres) == 0) character(0)
            else vapply(apres, function(i) i$id, character(1))

  ajoutes <- setdiff(ids_ap, ids_av)
  retires <- setdiff(ids_av, ids_ap)
  communs <- intersect(ids_av, ids_ap)

  trouver <- function(liste, id) {
    for (i in liste) if (identical(i$id, id)) return(i)
    NULL
  }

  modifies <- character(0)
  for (id in communs) {
    a <- trouver(avant, id)
    b <- trouver(apres, id)
    if (!identical(a, b)) modifies <- c(modifies, id)
  }

  txt <- character(0)
  if (length(ajoutes) > 0)
    txt <- c(txt, paste("Ajoutés :", paste(ajoutes, collapse = ", ")))
  if (length(retires) > 0)
    txt <- c(txt, paste("Retirés :", paste(retires, collapse = ", ")))
  if (length(modifies) > 0)
    txt <- c(txt, paste("Modifiés :", paste(modifies, collapse = ", ")))
  if (length(txt) == 0) txt <- "Aucune différence."

  list(ajoutes = ajoutes, retires = retires, modifies = modifies,
       resume = paste(txt, collapse = " | "))
}


## ------------------------------------------------------------------ ##
##  Auto-test                                                          ##
## ------------------------------------------------------------------ ##

# Ecrit dans un dossier temporaire, jamais dans tes vraies versions.
# Necessite que Moteur_V4.R soit charge (pour couleur_valide).
tester_historique <- function() {
  tmp <- file.path(tempdir(), paste0("versions-test-", as.integer(Sys.time())))
  ok <- 0
  total <- 0

  v <- function(intitule, condition) {
    total <<- total + 1
    if (isTRUE(condition)) ok <<- ok + 1
    cat(if (isTRUE(condition)) "  OK    " else "  ECHEC ", intitule, "\n", sep = "")
  }

  cfg <- list(
    list(id = "a", nom = "Mesure A", type = "saisie", valeur = 100,
         couleur = "#A1B2C3"),
    list(id = "b", nom = "Mesure B", type = "saisie", valeur = 50,
         couleur = "#17548C"),
    list(id = "c", nom = "Ratio C", type = "calcule",
         termes = list(list(genre = "indicateur", id = "a"),
                       list(genre = "indicateur", id = "b"),
                       list(genre = "constante", valeur = 100)),
         operations = c("div", "mul"),
         couleur = "#2C6E52", pilotable = TRUE)
  )

  cat("Ecriture et relecture\n")
  f <- enregistrer_version(cfg, "test initial", "moi", dossier = tmp)
  v("le fichier existe",           file.exists(f))
  relu <- charger_version(f)
  v("3 indicateurs relus",         length(relu) == 3)
  v("le type est bien une chaine", identical(relu[[3]]$type, "calcule"))
  v("3 termes relus",              length(relu[[3]]$termes) == 3)
  v("2 operations relues",         length(relu[[3]]$operations) == 2)
  v("la constante est un nombre",  is.numeric(relu[[3]]$termes[[3]]$valeur))
  v("pilotable conservé",          isTRUE(relu[[3]]$pilotable))
  v("couleur conservée",           identical(relu[[1]]$couleur, "#A1B2C3"))
  # Le fixture ci-dessus ne definit ni graphe_simulation ni
  # graphe_evolution (format anterieur a leur ajout) : ils doivent
  # revenir a FALSE plutot que de faire echouer la lecture.
  v("graphe_simulation absent -> FALSE par defaut",
    isFALSE(relu[[1]]$graphe_simulation))
  v("graphe_evolution absent -> FALSE par defaut",
    isFALSE(relu[[1]]$graphe_evolution))

  cfg_graphes <- list(mesure("g1", "G1", 10, graphe_simulation = TRUE,
                             graphe_evolution = FALSE))
  f2 <- enregistrer_version(cfg_graphes, "avec reglages de graphique", "moi", dossier = tmp)
  relu2 <- charger_version(f2)
  v("graphe_simulation conservé à la relecture", isTRUE(relu2[[1]]$graphe_simulation))
  v("graphe_evolution conservé à la relecture", isFALSE(relu2[[1]]$graphe_evolution))

  v("curseur_actif absent -> TRUE par defaut (retro-compatibilite)",
    isTRUE(relu[[1]]$curseur_actif))
  cfg_sans_curseur <- list(mesure("m9", "M9", 5, curseur_actif = FALSE))
  f3 <- enregistrer_version(cfg_sans_curseur, "sans curseur", "moi", dossier = tmp)
  relu3 <- charger_version(f3)
  v("curseur_actif = FALSE conservé à la relecture", isFALSE(relu3[[1]]$curseur_actif))

  v("curseur_slider absent -> TRUE par defaut", isTRUE(relu[[1]]$curseur_slider))
  v("curseur_pas absent -> NA par defaut", is.na(relu[[1]]$curseur_pas))
  cfg_pas <- list(mesure("m10", "M10", 3, curseur_slider = FALSE, curseur_pas = 250))
  f4 <- enregistrer_version(cfg_pas, "sans glissiere", "moi", dossier = tmp)
  relu4 <- charger_version(f4)
  v("curseur_slider = FALSE conservé", isFALSE(relu4[[1]]$curseur_slider))
  v("curseur_pas conservé", identical(relu4[[1]]$curseur_pas, 250))

  cat("Operation unique : le piege auto_unbox\n")
  cfg1 <- list(
    list(id = "a", nom = "A", type = "saisie", valeur = 10),
    list(id = "b", nom = "B", type = "calcule",
         termes = list(list(genre = "indicateur", id = "a"),
                       list(genre = "constante", valeur = 2.5)),
         operations = "mul")
  )
  Sys.sleep(0.01)   # l'horodatage descend à la milliseconde
  f1 <- enregistrer_version(cfg1, "une seule operation", "moi", dossier = tmp)
  r1 <- charger_version(f1)
  v("2 indicateurs relus",     length(r1) == 2)
  v("l'operation unique survit", identical(r1[[2]]$operations, "mul"))

  cat("Listing\n")
  l <- lister_versions(tmp)
  # 5 enregistrements plus haut (f, f2, f3, f4, f1), dont 4 dans la même
  # seconde : avec l'ancien horodatage à la seconde, ils s'écrasaient et
  # ce test n'en voyait que 2. Il en faut bien 5 : rien n'est jamais écrasé.
  v("5 versions listees, aucune écrasée", nrow(l) == 5)
  v("la plus recente en premier", l$libelle[1] == "une seule operation")
  f_a <- enregistrer_version(cfg1, "rafale 1", "moi", dossier = tmp)
  f_b <- enregistrer_version(cfg1, "rafale 2", "moi", dossier = tmp)
  v("deux enregistrements immédiats -> deux fichiers distincts",
    !identical(f_a, f_b) && file.exists(f_a) && file.exists(f_b))
  unlink(c(f_a, f_b))

  cat("Conversion de l'ancien format\n")
  ancien <- list(id = "z", nom = "Ancien ratio", type = "calcule",
                 op_a = "a", operation = "div", op_b = "b",
                 post = "mul", coef = 100)
  conv <- normaliser_indicateur(ancien)
  v("ancien format converti",    !is.null(conv))
  v("3 termes apres conversion", length(conv$termes) == 3)
  v("operations reconstituees",  identical(conv$operations, c("div", "mul")))
  v("non pilotable par defaut",  isFALSE(conv$pilotable))

  cat("Robustesse\n")
  v("fichier inexistant -> NULL",
    is.null(charger_version("nexiste-pas.json")))
  mauvais <- file.path(tmp, "config-99999999-999999.json")
  writeLines("ceci n'est pas du json", mauvais)
  v("json casse ignore par le listing", nrow(lister_versions(tmp)) == 5)
  v("json casse -> NULL au chargement", is.null(charger_version(mauvais)))
  v("indicateur sans id rejete",
    is.null(normaliser_indicateur(list(nom = "X", type = "saisie"))))

  cat("Comparaison\n")
  cmp <- comparer_configs(cfg, cfg[1:2])
  v("c detecte comme retire", identical(cmp$retires, "c"))
  cmp2 <- comparer_configs(cfg, cfg)
  v("configs identiques", cmp2$resume == "Aucune différence.")
  cmp3 <- comparer_configs(list(), cfg)
  v("depuis une config vide", length(cmp3$ajoutes) == 3)

  unlink(tmp, recursive = TRUE)
  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
