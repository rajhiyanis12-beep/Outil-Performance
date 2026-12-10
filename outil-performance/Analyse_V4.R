# =====================================================================
#  Analyse_V4.R  --  projection de tendance et detection d'anomalie
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier.
#
#  Chargement (après Annees_V4.R, dont ce module réutilise les séries) :
#      source("Moteur_V4.R")
#      source("Historique_V4.R")
#      source("Referentiel_V4.R")
#      source("Annees_V4.R")
#      source("Analyse_V4.R")
#  Verification :  tester_analyse()
#
#  POURQUOI CES DEUX METHODES, ET PAS AUTRE CHOSE
#  Un reseau de neurones a besoin de beaucoup de donnees pour apprendre
#  quoi que ce soit d'utile. Ici, chaque indicateur n'a qu'une poignee
#  de points - un par année enregistree. Et surtout, tout cet outil
#  repose sur la même règle : une formule doit rester lisible et
#  verifiable, jamais une boite noire - c'est déjà pour ca qu'aucune
#  formule n'est jamais evaluee comme du texte libre (voir Import_V4.R).
#  Un modele de deep learning serait l'inverse exact de ce principe,
#  dans un outil de contrôle ou l'explicabilite compte plus que la
#  precision.
#
#  Deux methodes simples, entièrement explicables, suffisent :
#    projeter_tendance    une regression lineaire ordinaire sur
#                         l'historique, pour projeter la prochaine
#                         année - "la tendance des dernières années
#                         donne X pour l'an prochain."
#    detecter_anomalies   signale une variation d'une année sur l'autre
#                         qui depasse un SEUIL ABSOLU (en %), pas un
#                         test statistique relatif a l'historique.
#
#  CE DERNIER CHOIX MERITE UNE EXPLICATION : un z-score classique
#  (ecart a la moyenne, en ecarts-types) a ete essaye et rejete. Sur un
#  historique de 4 ou 5 points, une anomalie reelle gonfle elle-même la
#  moyenne et l'ecart-type calcules a partir d'elle, et finit souvent
#  par ne plus se signaler comme anomalie - vérifié noir sur blanc
#  avant d'écrire ce module. Un seuil absolu ("cette variation depasse
#  30 %") ne depend d'aucune hypothese sur ce qui est "normal" : il
#  reste fiable quel que soit le nombre d'années disponibles, ce qui
#  compte enormement ici puisque l'outil est neuf et l'historique
#  encore court pour la plupart des indicateurs.
# =====================================================================


## ------------------------------------------------------------------ ##
##  1. PROJECTION DE TENDANCE                                          ##
## ------------------------------------------------------------------ ##

# serie : un data.frame année / valeur, exactement la forme que renvoie
# serie_indicateur() (Annees_V4.R) - aucune conversion a faire entre
# les deux modules.
#
# Renvoie une liste avec $ok = FALSE et un message si la projection
# n'est pas possible (moins de deux années valides), sinon $ok = TRUE
# et le detail : la pente, le R² (a quel point la droite colle aux
# points reels), un avertissement de fiabilite fonde sur le nombre de
# points, et les valeurs projetees.
projeter_tendance <- function(serie, annees_futures = 1) {
  vide <- list(ok = FALSE, message = "",
               projections = data.frame(annee = character(0), valeur = numeric(0),
                                        stringsAsFactors = FALSE))
  
  s <- serie[is.finite(serie$valeur), , drop = FALSE]
  if (nrow(s) < 2) {
    vide$message <- "Au moins deux annees avec une valeur sont necessaires pour projeter une tendance."
    return(vide)
  }
  if (!is.finite(annees_futures) || annees_futures < 1) annees_futures <- 1
  
  x <- as.integer(s$annee)
  y <- s$valeur
  
  # Regression lineaire ordinaire : y = a + b*x. Deliberement simple -
  # le but est une projection explicable en une phrase ("la tendance
  # est de +b par an"), pas un modele ajuste finement.
  modele <- stats::lm(y ~ x)
  a <- unname(stats::coef(modele)[1])
  b <- unname(stats::coef(modele)[2])
  r2 <- summary(modele)$r.squared
  
  derniere_annee <- max(x)
  annees_proj <- (derniere_annee + 1):(derniere_annee + annees_futures)
  valeurs_proj <- a + b * annees_proj
  
  # Intervalle de prediction a 80% : une fourchette, pas seulement un
  # point, pour ne jamais laisser croire a une precision qu'une droite
  # sur si peu de points ne peut pas avoir. Volontairement 80% plutot
  # que 95% : avec un historique court, un intervalle a 95% s'elargit
  # au point de ne plus rien dire d'utile (vérifié : sur 5 points, un
  # intervalle a 95% est deux fois plus large qu'a 80%).
  #
  # Avec exactement 2 points, la droite passe exactement par les deux
  # et il ne reste AUCUN degré de liberte pour estimer une incertitude
  # residuelle - predict() renvoie NaN plutot qu'une erreur franche.
  # Verifie directement : impossible de laisser passer ce cas sans le
  # detecter, sous peine d'un intervalle silencieusement absurde.
  if (nrow(s) >= 3) {
    interv <- stats::predict(modele, newdata = data.frame(x = annees_proj),
                             interval = "prediction", level = 0.80)
    borne_basse <- as.numeric(interv[, "lwr"])
    borne_haute <- as.numeric(interv[, "upr"])
  } else {
    borne_basse <- rep(NA_real_, length(annees_proj))
    borne_haute <- rep(NA_real_, length(annees_proj))
  }
  
  # Une tendance batie sur 2 ou 3 points seulement est extremement
  # fragile : le dire explicitement, plutot que de laisser croire a
  # une projection fiable au même titre qu'avec un historique long.
  fiabilite <- if (nrow(s) < 3) "très faible (2 années seulement - à interpréter avec beaucoup de prudence)"
  else if (nrow(s) < 5) "faible (peu d'années de recul)"
  else "correcte"
  
  list(
    ok = TRUE,
    pente = b,
    r2 = r2,
    fiabilite = fiabilite,
    nb_annees_utilisees = nrow(s),
    projections = data.frame(annee = as.character(annees_proj),
                             valeur = as.numeric(valeurs_proj),
                             borne_basse = borne_basse,
                             borne_haute = borne_haute,
                             stringsAsFactors = FALSE)
  )
}


## ------------------------------------------------------------------ ##
##  2. DETECTION D'ANOMALIE                                            ##
## ------------------------------------------------------------------ ##

# Signale chaque année dont la variation par rapport a l'année
# précédente depasse seuil_pct, en valeur absolue. La toute première
# année n'a pas d'année précédente : sa variation est NA, elle ne peut
# donc jamais être signalee - il n'y a rien a quoi la comparer.
#
# Une variation dont l'année de depart vaut 0 est également NA (division
# par zero evitee), plutot que de produire Inf ou une variation illisible.
#
# anomalie_iqr : un second signal, complementaire, teste sur des
# scenarios concrets avant d'être ajoute (voir le repertoire de travail
# de cette session). Il regarde la position de chaque valeur par
# rapport a l'ensemble de la serie (mediane +/- 1.5 x IQR, les mêmes
# "moustaches de Tukey" que pour comparer des périmètres entre eux -
# detecter_ecarts_perimetres), plutot qu'une simple variation d'une
# année sur l'autre. Verifie empiriquement : plus fin que le seuil fixe
# des que 4 points sont disponibles - il ne confond pas une tendance
# reguliere avec une anomalie, et ne signale pas deux fois le même
# ecart (l'année du saut ET l'année suivante, qui "redescend"). Mais il
# devient AVEUGLE en dessous de 4 points : les quartiles se confondent
# alors avec les valeurs elles-mêmes et ne signalent presque jamais
# rien, même un écart énorme - vérifié manuellement avant d'écrire
# cette fonction. D'ou NA plutot qu'un FALSE trompeur en dessous de ce
# seuil : "non calcule" et "calcule et juge normal" ne sont pas la
# même chose. Les deux signaux restent côte à côte, aucun ne remplace
# l'autre : le seuil fixe reste le seul a fonctionner des 2 points,
# l'IQR devient plus fiable a partir de 4.
detecter_anomalies <- function(serie, seuil_pct = 30, facteur_iqr = 1.5) {
  vide <- data.frame(annee = character(0), valeur = numeric(0),
                     variation_pct = numeric(0), anomalie = logical(0),
                     anomalie_iqr = logical(0),
                     stringsAsFactors = FALSE)
  
  s <- serie[is.finite(serie$valeur), , drop = FALSE]
  if (nrow(s) < 2) return(vide)
  s <- s[order(as.integer(s$annee)), , drop = FALSE]
  
  denom <- s$valeur[-nrow(s)]
  variations <- c(NA_real_,
                  ifelse(denom == 0, NA_real_, diff(s$valeur) / denom * 100))
  
  if (nrow(s) >= 4) {
    q1  <- stats::quantile(s$valeur, 0.25, names = FALSE)
    q3  <- stats::quantile(s$valeur, 0.75, names = FALSE)
    iqr <- q3 - q1
    borne_basse <- q1 - facteur_iqr * iqr
    borne_haute <- q3 + facteur_iqr * iqr
    anomalie_iqr <- s$valeur < borne_basse | s$valeur > borne_haute
  } else {
    anomalie_iqr <- rep(NA, nrow(s))
  }
  
  data.frame(
    annee = s$annee, valeur = s$valeur, variation_pct = variations,
    anomalie = is.finite(variations) & abs(variations) >= seuil_pct,
    anomalie_iqr = anomalie_iqr,
    stringsAsFactors = FALSE
  )
}


## ------------------------------------------------------------------ ##
##  3. APPLICATION A PLUSIEURS INDICATEURS D'UN PERIMETRE              ##
## ------------------------------------------------------------------ ##
#
#  Ces deux fonctions font le lien avec Annees_V4.R : elles recuperent
#  la serie de chaque indicateur via serie_indicateur(), puis lui
#  appliquent l'une des deux methodes ci-dessus. Aucune duplication de
#  logique - le calcul reste dans projeter_tendance()/detecter_anomalies().

projeter_tendances_perimetre <- function(slug, ids, racine = DOSSIER_DONNEES,
                                         annees_futures = 1) {
  vide <- data.frame(id = character(0), nom = character(0),
                     annee = character(0), valeur = numeric(0),
                     borne_basse = numeric(0), borne_haute = numeric(0),
                     fiabilite = character(0), stringsAsFactors = FALSE)
  ids <- as.character(unlist(ids))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  if (length(ids) == 0) return(vide)
  
  dispo <- indicateurs_disponibles(slug, racine)
  nom_de <- function(x) {
    k <- which(dispo$id == x)
    if (length(k) == 0) x else dispo$nom[k[1]]
  }
  
  morceaux <- lapply(ids, function(id) {
    s <- serie_indicateur(slug, id, racine)
    p <- projeter_tendance(s, annees_futures)
    if (!isTRUE(p$ok)) return(NULL)
    data.frame(id = id, nom = nom_de(id),
               annee = p$projections$annee, valeur = p$projections$valeur,
               borne_basse = p$projections$borne_basse,
               borne_haute = p$projections$borne_haute,
               fiabilite = p$fiabilite, stringsAsFactors = FALSE)
  })
  morceaux <- Filter(Negate(is.null), morceaux)
  if (length(morceaux) == 0) return(vide)
  do.call(rbind, morceaux)
}

# annee_debut / annee_fin : même plage facultative que serie_indicateur(),
# pour que l'écran d'anomalies suive la période choisie pour l'évolution.
# La première année de la plage n'a pas d'année précédente DANS la plage :
# elle ne peut donc pas être signalée - on juge la période affichée, pas
# ce qui se passe en dehors.
detecter_anomalies_perimetre <- function(slug, ids, racine = DOSSIER_DONNEES,
                                         seuil_pct = 30,
                                         annee_debut = NULL, annee_fin = NULL) {
  vide <- data.frame(id = character(0), nom = character(0),
                     annee = character(0), valeur = numeric(0),
                     variation_pct = numeric(0), anomalie_iqr = logical(0),
                     stringsAsFactors = FALSE)
  ids <- as.character(unlist(ids))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  if (length(ids) == 0) return(vide)
  
  dispo <- indicateurs_disponibles(slug, racine)
  nom_de <- function(x) {
    k <- which(dispo$id == x)
    if (length(k) == 0) x else dispo$nom[k[1]]
  }
  
  morceaux <- lapply(ids, function(id) {
    s <- serie_indicateur(slug, id, racine, annee_debut, annee_fin)
    a <- detecter_anomalies(s, seuil_pct)
    # Les lignes retenues restent celles du seuil fixe - le seul
    # signal fiable quel que soit le nombre d'années disponibles.
    # anomalie_iqr vient seulement en confirmation/nuance a côté,
    # jamais comme filtre : NA quand il n'y a pas assez de points pour
    # le calculer (voir detecter_anomalies).
    # a$anomalie est un vecteur logique sans NA par construction
    # (is.finite() ecarte déjà les cas non comparables) : un simple
    # filtre booleen suffit, pas besoin de isTRUE() ligne par ligne.
    a <- a[a$anomalie, , drop = FALSE]
    if (nrow(a) == 0) return(NULL)
    data.frame(id = id, nom = nom_de(id), annee = a$annee, valeur = a$valeur,
               variation_pct = a$variation_pct, anomalie_iqr = a$anomalie_iqr,
               stringsAsFactors = FALSE)
  })
  morceaux <- Filter(Negate(is.null), morceaux)
  if (length(morceaux) == 0) return(vide)
  do.call(rbind, morceaux)
}


# Le second signal (anomalie_iqr) en clair, pour l'interface. Trois cas,
# trois libellés : NA veut dire « pas calculé », jamais « normal » - les
# confondre ferait croire à une confirmation qui n'a pas eu lieu.
libelle_confirmation_iqr <- function(x) {
  x <- as.logical(x)
  ifelse(is.na(x), "non calculé (moins de 4 années)",
         ifelse(x, "oui : valeur hors norme", "non : variation forte mais valeur dans la norme"))
}


## ------------------------------------------------------------------ ##
##  3bis. COMPARAISON ENTRE PERIMETRES (ECART A LA MEDIANE DES PAIRS)  ##
## ------------------------------------------------------------------ ##
#
#  Même indicateur, même année, mais compare a travers les DIFFERENTS
#  périmètres plutot qu'a travers les années d'un seul. Cette approche
#  compense exactement la faiblesse des methodes précédentes : elles
#  ont besoin d'un long historique que l'outil, encore jeune, n'a pas
#  encore. Comparer des périmètres entre eux, a une même date, ne
#  depend d'aucun historique - seulement d'avoir assez de périmètres
#  enregistres cette année-la, ce qui devient de plus en plus vrai a
#  mesure que l'outil se deploie a plus de services.
#
#  La mediane et l'ecart interquartile (IQR) sont utilises plutot que
#  la moyenne et l'ecart-type : ce sont des statistiques ROBUSTES,
#  c'est-a-dire peu perturbees par un ou deux périmètres eux-mêmes
#  extremes - contrairement au piege déjà rencontre avec le z-score
#  classique sur les series temporelles courtes.

# L'ensemble des codes d'indicateurs rencontres chez AU MOINS UN
# périmètre, pour une année donnee - le pendant, a travers les
# PERIMETRES, de indicateurs_disponibles() (Annees_V4.R), qui fait la
# même chose a travers les ANNEES d'un seul périmètre. Sert a peupler
# la liste de choix de l'écran de comparaison, sans obliger l'admin a
# déjà savoir quel code chercher.
indicateurs_disponibles_annee <- function(ref, annee, racine = DOSSIER_DONNEES) {
  vide <- data.frame(id = character(0), nom = character(0),
                     nb_perimetres = integer(0), graphe_evolution = logical(0),
                     stringsAsFactors = FALSE)
  perims <- lister_perimetres(ref)
  if (nrow(perims) == 0) return(vide)
  
  vus <- list()
  for (k in seq_len(nrow(perims))) {
    cfg <- config_annee(perims$slug[k], annee, racine)
    if (is.null(cfg)) next
    for (i in cfg) {
      # graphe_evolution est vrai dès qu'AU MOINS UN service a coché la
      # case pour cet indicateur : le réglage est propre à chaque
      # service, alors que la liste servie ici est commune à tous.
      # Exiger l'unanimité ferait disparaître un indicateur parce qu'un
      # seul service ne l'a pas cochée, ce qui serait déroutant.
      if (is.null(vus[[i$id]])) {
        vus[[i$id]] <- list(nom = i$nom, n = 1L, evo = isTRUE(i$graphe_evolution))
      } else {
        vus[[i$id]]$n <- vus[[i$id]]$n + 1L
        vus[[i$id]]$evo <- vus[[i$id]]$evo || isTRUE(i$graphe_evolution)
      }
    }
  }
  if (length(vus) == 0) return(vide)
  data.frame(id = names(vus), nom = vapply(vus, function(x) x$nom, character(1)),
             nb_perimetres = vapply(vus, function(x) x$n, integer(1)),
             graphe_evolution = vapply(vus, function(x) x$evo, logical(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

# La plus récente année renseignée chez AU MOINS UN périmètre du
# référentiel, ou NA s'il n'y en a aucune. Sert d'année par défaut aux
# écrans de comparaison : l'année civile en cours, elle, n'a souvent
# encore aucune donnée (en octobre 2026, personne n'a saisi 2026), et
# l'écran paraissait vide sans raison apparente.
derniere_annee_renseignee <- function(ref, racine = DOSSIER_DONNEES) {
  perims <- lister_perimetres(ref)
  if (nrow(perims) == 0) return(NA_character_)
  annees <- unlist(lapply(perims$slug, function(s) annees_renseignees(s, racine)))
  if (length(annees) == 0) return(NA_character_)
  as.character(max(as.integer(annees)))
}

# La valeur d'un indicateur, pour un périmètre et une année donnes,
# calculee a partir de ses valeurs de base (jamais des valeurs
# simulees - la comparaison porte sur la situation reelle enregistree).
valeur_perimetre_annee <- function(slug, id, annee, racine = DOSSIER_DONNEES) {
  cfg <- config_annee(slug, annee, racine)
  if (is.null(cfg)) return(NA_real_)
  ids <- vapply(cfg, function(i) i$id, character(1))
  if (!(id %in% ids)) return(NA_real_)
  v <- calculer_tout(cfg, valeurs_de_base(cfg))
  x <- as.numeric(v[[id]])
  if (is.null(x) || length(x) != 1 || !is.finite(x)) NA_real_ else x
}

# La valeur de l'indicateur "id" pour l'année donnee, chez TOUS les
# périmètres du referentiel qui la possedent. Une ligne par périmètre
# qui a une valeur exploitable ; les autres sont silencieusement
# absents (pas de NA a gerer plus loin).
comparer_perimetres <- function(ref, id, annee, racine = DOSSIER_DONNEES) {
  vide <- data.frame(slug = character(0), libelle = character(0),
                     valeur = numeric(0), stringsAsFactors = FALSE)
  perims <- lister_perimetres(ref)
  if (nrow(perims) == 0) return(vide)
  
  lignes <- lapply(seq_len(nrow(perims)), function(k) {
    x <- valeur_perimetre_annee(perims$slug[k], id, annee, racine)
    if (!is.finite(x)) return(NULL)
    data.frame(slug = perims$slug[k], libelle = perims$libelle[k],
               valeur = x, stringsAsFactors = FALSE)
  })
  lignes <- Filter(Negate(is.null), lignes)
  if (length(lignes) == 0) return(vide)
  do.call(rbind, lignes)
}

# Comme comparer_perimetres(), mais sur PLUSIEURS années et pour une
# liste de périmètres donnee plutot que tout le referentiel - la
# matière première d'une courbe pluriannuelle avec une ligne par
# service. A la difference d'agreger_perimetres() (Vue Direction), les
# services restent separes : rien n'est somme ni moyenne, et
# l'appariement se fait par CODE (id), pas par libellé - la même
# convention que comparer_perimetres, puisque cette fonction sert le
# même écran.
series_comparees <- function(slugs, id, racine = DOSSIER_DONNEES,
                             annee_debut = NULL, annee_fin = NULL) {
  vide <- data.frame(slug = character(0), annee = character(0),
                     valeur = numeric(0), stringsAsFactors = FALSE)
  slugs <- as.character(unlist(slugs))
  slugs <- slugs[!is.na(slugs) & nzchar(slugs)]
  if (length(slugs) == 0 || !nzchar(trimws(id))) return(vide)
  
  # Comme agreger_perimetres() : un code qui n'existe chez AUCUN des
  # services donnés, aucune année, ne doit pas produire une ligne NA
  # par service et par année (ce que ferait serie_indicateur() appliqué
  # tel quel), mais un tableau vide.
  connu <- any(vapply(slugs, function(s) id %in% indicateurs_disponibles(s, racine)$id,
                      logical(1)))
  if (!connu) return(vide)
  
  morceaux <- lapply(slugs, function(s) {
    ser <- serie_indicateur(s, id, racine, annee_debut, annee_fin)
    if (nrow(ser) == 0) return(NULL)
    ser$slug <- s
    ser[, c("slug", "annee", "valeur")]
  })
  morceaux <- Filter(Negate(is.null), morceaux)
  if (length(morceaux) == 0) return(vide)
  do.call(rbind, morceaux)
}

# Pour le TRACÉ uniquement : ajoute une ligne valeur = NA pour chaque
# année manquante à l'intérieur d'une série (entre sa première et sa
# dernière année), groupe par groupe. Sans ces NA, une courbe relie
# directement 2022 à 2024 quand 2023 manque - une droite trompeuse,
# alors que serie_indicateur() produit déjà des NA justement pour que
# le trou se voie. Avec eux, geom_line() interrompt la courbe.
#
# Les fonctions de données (series_comparees, agreger_perimetres)
# continuent de ne renvoyer que de vraies lignes : c'est le graphique,
# et lui seul, qui a besoin de connaître les trous.
#   d       un data.frame avec au moins les colonnes annee et valeur
#   groupe  les colonnes qui identifient une série (ex. c("slug"))
completer_annees <- function(d, groupe) {
  if (is.null(d) || nrow(d) == 0) return(d)
  cle <- do.call(paste, c(d[groupe], sep = "\u0001"))
  ajouts <- lapply(unique(cle), function(k) {
    s <- d[cle == k, , drop = FALSE]
    a <- as.integer(s$annee)
    a <- a[!is.na(a)]
    if (length(a) < 2) return(NULL)
    manquantes <- setdiff(seq(min(a), max(a)), a)
    if (length(manquantes) == 0) return(NULL)
    lignes <- s[rep(1, length(manquantes)), , drop = FALSE]
    autres <- setdiff(names(d), groupe)
    lignes[autres] <- NA
    lignes$annee <- as.character(manquantes)
    lignes$valeur <- NA_real_
    lignes
  })
  ajouts <- Filter(Negate(is.null), ajouts)
  if (length(ajouts) == 0) return(d)
  res <- rbind(d, do.call(rbind, ajouts))
  res <- res[order(do.call(paste, c(res[groupe], sep = "\u0001")), as.integer(res$annee)), ,
             drop = FALSE]
  rownames(res) <- NULL
  res
}

# Ajoute a comparer_perimetres() l'ecart a la mediane et le signalement
# des périmètres hors des "moustaches de Tukey" - la règle standard
# mediane +/- facteur_iqr x IQR, ici avec le facteur 1.5 habituel.
#
# En dessous de 4 périmètres comparables, la comparaison n'a pas de
# sens statistique : la fonction le signale plutot que de calculer un
# ecart trompeur sur un echantillon minuscule.
#
# LIMITE VERIFIEE, MEME A PARTIR DE 4 : avec un petit nombre de
# périmètres, la methode distingue bien UN point isole du reste, mais
# PAS deux groupes legitimement differents. Exemple teste : les valeurs
# 50, 55, 500, 510 (deux paires nettement separees) ne declenchent
# AUCUN signalement a 4 périmètres - les quartiles capturent les deux
# groupes a la fois. Ce n'est pas une erreur de la methode, c'est une
# conséquence normale d'un echantillon minuscule ; d'ou le message
# d'avertissement plus doux ci-dessous entre 4 et 7 périmètres (le
# calcul a lieu, le resultat reste a lire avec cette limite en tete).
detecter_ecarts_perimetres <- function(ref, id, annee, racine = DOSSIER_DONNEES,
                                       facteur_iqr = 1.5, slugs = NULL) {
  d <- comparer_perimetres(ref, id, annee, racine)
  # Restreindre la comparaison a une selection de périmètres change le
  # groupe de référence lui-même : la mediane, la moyenne et les
  # quartiles sont recalcules sur les seuls périmètres retenus. C'est
  # bien le comportement voulu - comparer un service "aux autres" n'a
  # de sens que si "les autres" sont ceux qu'on a choisi de comparer.
  # D'ou ce filtre ICI, avant tout calcul, plutot qu'un masquage de
  # lignes a l'affichage qui laisserait des ecarts calcules sur des
  # services absents du tableau.
  if (!is.null(slugs)) {
    slugs <- as.character(unlist(slugs))
    d <- d[d$slug %in% slugs, , drop = FALSE]
  }
  if (nrow(d) == 0) {
    d$mediane_pairs <- numeric(0)
    d$moyenne_pairs <- numeric(0)
    d$ecart_mediane_pct <- numeric(0)
    d$ecart_moyenne_pct <- numeric(0)
    d$hors_norme <- logical(0)
    attr(d, "message") <- "Aucun perimetre ne renseigne cet indicateur pour cette annee."
    return(d)
  }
  
  # Se situer par rapport a la moyenne et a la mediane est une simple
  # description de l'echantillon : c'est lisible et honnete des 2
  # périmètres, il n'y a aucune raison de le masquer. Seul le
  # SIGNALEMENT "hors norme" ci-dessous exige un echantillon suffisant,
  # parce que lui pretend distinguer l'anormal du normal - et ne peut
  # pas le faire sur 2 ou 3 valeurs.
  med <- stats::median(d$valeur)
  moy <- mean(d$valeur)
  d$mediane_pairs <- med
  d$moyenne_pairs <- moy
  d$ecart_mediane_pct <- if (med != 0) (d$valeur - med) / med * 100 else NA_real_
  d$ecart_moyenne_pct <- if (moy != 0) (d$valeur - moy) / moy * 100 else NA_real_
  
  if (nrow(d) < 4) {
    d$hors_norme <- NA
    attr(d, "message") <- paste0("Seulement ", nrow(d), " perimetre(s) comparable(s) : ",
                                 "les ecarts restent affiches, mais au moins 4 sont ",
                                 "necessaires pour signaler un perimetre hors norme.")
    return(d)
  }
  
  q1  <- stats::quantile(d$valeur, 0.25, names = FALSE)
  q3  <- stats::quantile(d$valeur, 0.75, names = FALSE)
  iqr <- q3 - q1
  d$hors_norme <- d$valeur < (q1 - facteur_iqr * iqr) | d$valeur > (q3 + facteur_iqr * iqr)
  attr(d, "message") <- if (nrow(d) < 8) {
    paste0("Seulement ", nrow(d), " perimetres comparables : la methode repere bien un ",
           "perimetre isole, mais peut manquer deux groupes distincts si l'echantillon ",
           "reste aussi reduit. A lire avec prudence.")
  } else ""
  d
}


## ------------------------------------------------------------------ ##
##  3ter. REGROUPER PLUSIEURS PERIMETRES (VUE DIRECTION)               ##
## ------------------------------------------------------------------ ##
#
#  "Toutes les amendes de tout le métier Amendes, additionnees, année
#  par année." Contrairement a comparer_perimetres() (une même année,
#  plusieurs périmètres côte à côte), ceci CONSOLIDE plusieurs
#  périmètres en UNE seule serie pluriannuelle - la matière première
#  d'un graphique d'evolution, mais pour un regroupement libre plutot
#  qu'un seul périmètre.
#
#  Le regroupement se fait par LIBELLE, jamais par code : deux services
#  n'ont aucune raison d'avoir choisi le même code technique pour "la
#  même" mesure, alors qu'ils lui donnent souvent un nom reconnaissable.
#  C'est le même choix, et la même raison, que l'appariement par
#  libellé déjà utilise a l'import (Import_V4.R).

# Les noms d'indicateurs rencontres chez AU MOINS UN des périmètres
# donnes, toutes années confondues - pour peupler une liste de choix
# sans obliger a deviner un nom a l'avance.
# graphe_evolution : vrai dès qu'AU MOINS UN périmètre a coché la case
# « Évolution » pour un indicateur de ce nom - la même règle que
# indicateurs_disponibles_annee(), pour que Vue Direction et Comparer
# les services proposent les mêmes indicateurs.
noms_disponibles_perimetres <- function(slugs, racine = DOSSIER_DONNEES) {
  vide <- data.frame(nom = character(0), nb_perimetres = integer(0),
                     graphe_evolution = logical(0), stringsAsFactors = FALSE)
  slugs <- as.character(unlist(slugs))
  slugs <- slugs[!is.na(slugs) & nzchar(slugs)]
  if (length(slugs) == 0) return(vide)

  vus <- list()
  for (slug in slugs) {
    d <- indicateurs_disponibles(slug, racine)
    if (nrow(d) == 0) next
    for (nom in unique(d$nom)) {
      cle <- tolower(trimws(nom))
      evo <- any(d$graphe_evolution[d$nom == nom])
      if (is.null(vus[[cle]])) vus[[cle]] <- list(nom = nom, n = 1L, evo = evo)
      else {
        vus[[cle]]$n <- vus[[cle]]$n + 1L
        vus[[cle]]$evo <- vus[[cle]]$evo || evo
      }
    }
  }
  if (length(vus) == 0) return(vide)
  data.frame(nom = vapply(vus, function(x) x$nom, character(1)),
             nb_perimetres = vapply(vus, function(x) x$n, integer(1)),
             graphe_evolution = vapply(vus, function(x) isTRUE(x$evo), logical(1)),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Consolide, année par année, la valeur de l'indicateur portant ce nom
# (comparaison insensible a la casse et aux espaces) chez tous les
# périmètres donnes - une somme ou une moyenne, au choix. Une année ou
# aucun des périmètres n'a l'indicateur donne NA, ce qui crée une
# rupture visible dans le graphique plutot qu'un zero trompeur.
agreger_perimetres <- function(slugs, nom_indicateur, racine = DOSSIER_DONNEES,
                               annee_debut = NULL, annee_fin = NULL,
                               methode = c("somme", "moyenne")) {
  methode <- match.arg(methode)
  vide <- data.frame(annee = character(0), valeur = numeric(0),
                     nb_perimetres = integer(0), stringsAsFactors = FALSE)
  
  slugs <- as.character(unlist(slugs))
  slugs <- slugs[!is.na(slugs) & nzchar(slugs)]
  if (length(slugs) == 0 || !nzchar(trimws(nom_indicateur))) return(vide)
  
  annees <- unique(unlist(lapply(slugs, function(s) annees_renseignees(s, racine))))
  if (length(annees) == 0) return(vide)
  annees <- sort(annees)
  if (!is.null(annee_debut)) annees <- annees[as.integer(annees) >= as.integer(annee_debut)]
  if (!is.null(annee_fin))   annees <- annees[as.integer(annees) <= as.integer(annee_fin)]
  if (length(annees) == 0) return(vide)
  
  cle <- tolower(trimws(nom_indicateur))
  
  # Un nom qui ne correspond a AUCUN indicateur, chez aucun périmètre,
  # aucune année : rien a agreger. Sans ce contrôle, la boucle
  # ci-dessous produirait quand même une ligne par année (valeur NA,
  # nb_perimetres = 0) au lieu du tableau vide attendu - la difference
  # entre "personne n'a renseigne cette année-la" (une vraie ligne, NA)
  # et "cet indicateur n'existe nulle part" (rien du tout).
  noms_connus <- tolower(trimws(noms_disponibles_perimetres(slugs, racine)$nom))
  if (!(cle %in% noms_connus)) return(vide)
  
  lignes <- lapply(annees, function(a) {
    valeurs_annee <- numeric(0)
    for (slug in slugs) {
      cfg <- config_annee(slug, a, racine)
      if (is.null(cfg)) next
      noms_cfg <- vapply(cfg, function(i) tolower(trimws(i$nom)), character(1))
      k <- which(noms_cfg == cle)
      if (length(k) == 0) next
      v <- calculer_tout(cfg, valeurs_de_base(cfg))
      x <- as.numeric(v[[cfg[[k[1]]]$id]])
      if (is.finite(x)) valeurs_annee <- c(valeurs_annee, x)
    }
    valeur_agregee <- if (length(valeurs_annee) == 0) NA_real_
    else if (methode == "somme") sum(valeurs_annee)
    else mean(valeurs_annee)
    data.frame(annee = a, valeur = valeur_agregee,
               nb_perimetres = length(valeurs_annee), stringsAsFactors = FALSE)
  })
  do.call(rbind, lignes)
}


## ------------------------------------------------------------------ ##
##  4. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

tester_analyse <- function() {
  tmp <- file.path(tempdir(), paste0("analyse-test-", as.integer(Sys.time())))
  ok <- 0; total <- 0
  
  v <- function(intitule, condition) {
    total <<- total + 1
    if (isTRUE(condition)) ok <<- ok + 1
    cat(if (isTRUE(condition)) "  OK    " else "  ECHEC ", intitule, "\n", sep = "")
  }
  
  cat("Projection de tendance\n")
  serie_lineaire <- data.frame(annee = c("2022","2023","2024","2025"),
                               valeur = c(100,110,120,130),
                               stringsAsFactors = FALSE)
  p1 <- projeter_tendance(serie_lineaire)
  v("projection possible", isTRUE(p1$ok))
  v("pente correcte (+10/an)", abs(p1$pente - 10) < 1e-6)
  v("R2 parfait sur une droite exacte", abs(p1$r2 - 1) < 1e-9)
  v("projection 2026 = 140", abs(p1$projections$valeur[1] - 140) < 1e-6)
  # Avec 4 points, le seuil documente ("correcte" a partir de 5) place
  # encore la fiabilite en "faible" : le test précédent attendait
  # "correcte" par erreur, alors que le code a toujours appliqué la
  # règle documentée en tête de fichier.
  v("fiabilite 'faible' avec 4 points (le seuil documente est 5)",
    identical(p1$fiabilite, "faible (peu d'années de recul)"))
  
  serie_5pts <- data.frame(annee = c("2021","2022","2023","2024","2025"),
                           valeur = c(90,100,110,120,130),
                           stringsAsFactors = FALSE)
  v("fiabilite 'correcte' a partir de 5 points",
    identical(projeter_tendance(serie_5pts)$fiabilite, "correcte"))
  
  cat("Intervalle de prediction\n")
  p5 <- projeter_tendance(serie_5pts)
  v("borne basse en dessous de la projection", p5$projections$borne_basse[1] < p5$projections$valeur[1])
  v("borne haute au dessus de la projection", p5$projections$borne_haute[1] > p5$projections$valeur[1])
  v("intervalle fini (pas de NA/NaN avec 5 points)",
    is.finite(p5$projections$borne_basse[1]) && is.finite(p5$projections$borne_haute[1]))
  
  # Cas critique : avec exactement 2 points, la droite passe pile par
  # les deux et il ne reste aucun degré de liberte pour une incertitude
  # residuelle - sans ce garde-fou explicite dans le code, predict()
  # renverrait NaN silencieusement (vérifié manuellement avant d'écrire
  # ce test).
  serie_2pts <- data.frame(annee = c("2024","2025"), valeur = c(100,120),
                           stringsAsFactors = FALSE)
  p2 <- projeter_tendance(serie_2pts)
  v("2 points : projection quand même fournie", isTRUE(p2$ok))
  v("2 points : intervalle absent plutot que NaN",
    is.na(p2$projections$borne_basse[1]) && is.na(p2$projections$borne_haute[1]))
  
  serie_bruitee <- data.frame(annee = c("2022","2023","2024","2025"),
                              valeur = c(100,108,119,125),
                              stringsAsFactors = FALSE)
  p2 <- projeter_tendance(serie_bruitee, annees_futures = 2)
  v("pente cohérente (proche de +8.6/an)", abs(p2$pente - 8.6) < 1e-6)
  v("2 années projetees", nrow(p2$projections) == 2)
  v("projection 2026 correcte", abs(p2$projections$valeur[1] - 134.5) < 1e-6)
  v("projection 2027 correcte", abs(p2$projections$valeur[2] - 143.1) < 1e-6)
  
  serie_courte <- data.frame(annee = c("2024","2025"), valeur = c(50,60),
                             stringsAsFactors = FALSE)
  p3 <- projeter_tendance(serie_courte)
  v("2 points : projection possible mais signalee fragile",
    isTRUE(p3$ok) && grepl("très faible", p3$fiabilite))
  
  p4 <- projeter_tendance(data.frame(annee = "2025", valeur = 50))
  v("1 seul point : projection impossible", !isTRUE(p4$ok))
  v("message explicite", nzchar(p4$message))
  
  cat("Detection d'anomalie\n")
  serie_anomalie <- data.frame(
    annee = c("2020","2021","2022","2023","2024","2025"),
    valeur = c(100,102,104,103,105,300), stringsAsFactors = FALSE)
  a1 <- detecter_anomalies(serie_anomalie)
  v("première année jamais signalee (rien a comparer)", is.na(a1$variation_pct[1]))
  v("années stables non signalees",
    !any(a1$anomalie[2:5]))
  v("le saut de 2025 est signale", isTRUE(a1$anomalie[6]))
  v("variation 2025 correcte (~185.7%)",
    abs(a1$variation_pct[6] - 185.714285714) < 1e-6)
  
  serie_stable <- data.frame(annee = c("2022","2023","2024","2025"),
                             valeur = c(100,102,99,101), stringsAsFactors = FALSE)
  a2 <- detecter_anomalies(serie_stable)
  v("aucune anomalie sur une serie stable", !any(a2$anomalie, na.rm = TRUE))
  
  serie_seuil <- data.frame(annee = c("2024","2025"), valeur = c(100,140),
                            stringsAsFactors = FALSE)
  a3 <- detecter_anomalies(serie_seuil, seuil_pct = 30)
  v("+40% signale avec un seuil a 30%", isTRUE(a3$anomalie[2]))
  a4 <- detecter_anomalies(serie_seuil, seuil_pct = 50)
  v("+40% non signale avec un seuil a 50%", !isTRUE(a4$anomalie[2]))
  
  serie_zero <- data.frame(annee = c("2024","2025"), valeur = c(0,50),
                           stringsAsFactors = FALSE)
  a5 <- detecter_anomalies(serie_zero)
  v("variation depuis zero -> NA, jamais une erreur",
    is.na(a5$variation_pct[2]) && !isTRUE(a5$anomalie[2]))
  
  cat("Second signal : anomalie_iqr\n")
  v("moins de 4 points -> anomalie_iqr = NA (pas assez pour être fiable)",
    all(is.na(a3$anomalie_iqr)))
  
  serie_iqr4 <- data.frame(annee = c("2022","2023","2024","2025"),
                           valeur = c(100,105,98,176), stringsAsFactors = FALSE)
  a6 <- detecter_anomalies(serie_iqr4)
  v("4 points : le vrai saut est repere par les deux signaux",
    isTRUE(a6$anomalie[4]) && isTRUE(a6$anomalie_iqr[4]))
  
  # Verifie le point precis de l'experience prealable : une tendance
  # REGULIERE (chaque année +30%) declenche le seuil fixe a chaque
  # étape, alors qu'aucune de ces années n'est individuellement
  # aberrante par rapport aux autres - exactement ce que l'IQR est
  # cense eviter.
  serie_tendance <- data.frame(annee = c("2022","2023","2024","2025"),
                               valeur = c(100,130,169,220), stringsAsFactors = FALSE)
  a7 <- detecter_anomalies(serie_tendance)
  v("tendance reguliere : le seuil fixe se declenche a chaque étape (attendu)",
    all(a7$anomalie[2:4]))
  v("tendance reguliere : l'IQR ne signale rien (comportement recherche)",
    !any(a7$anomalie_iqr, na.rm = TRUE))
  
  # Une anomalie au milieu de la série crée DEUX grosses variations
  # (le saut, puis le retour a la normale) : le seuil fixe signale les
  # deux années, l'IQR une seule - celle qui est reellement hors norme.
  serie_milieu <- data.frame(annee = c("2021","2022","2023","2024","2025"),
                             valeur = c(100,102,210,99,101), stringsAsFactors = FALSE)
  a8 <- detecter_anomalies(serie_milieu)
  v("anomalie au milieu : le seuil fixe signale aussi l'année suivante",
    isTRUE(a8$anomalie[3]) && isTRUE(a8$anomalie[4]))
  v("anomalie au milieu : l'IQR ne signale que la vraie anomalie",
    isTRUE(a8$anomalie_iqr[3]) && !isTRUE(a8$anomalie_iqr[4]))
  
  v("moins de 2 points -> tableau vide",
    nrow(detecter_anomalies(data.frame(annee = "2025", valeur = 10))) == 0)
  
  cat("Application a un perimetre (integration avec Annees_V4.R)\n")
  slug <- slug_perimetre("sip", "test-analyse")
  for (a in c("2022","2023","2024","2025")) creer_annee(slug, a, tmp)
  
  cfg_2022 <- list(mesure("pec", "PEC nettes", 100), mesure("recl", "Reclamations", 20))
  cfg_2023 <- list(mesure("pec", "PEC nettes", 110), mesure("recl", "Reclamations", 21))
  cfg_2024 <- list(mesure("pec", "PEC nettes", 120), mesure("recl", "Reclamations", 19))
  cfg_2025 <- list(mesure("pec", "PEC nettes", 130), mesure("recl", "Reclamations", 60))
  enregistrer_annee(slug, "2022", cfg_2022, "init", "moi", tmp)
  enregistrer_annee(slug, "2023", cfg_2023, "init", "moi", tmp)
  enregistrer_annee(slug, "2024", cfg_2024, "init", "moi", tmp)
  enregistrer_annee(slug, "2025", cfg_2025, "init", "moi", tmp)
  
  proj <- projeter_tendances_perimetre(slug, c("pec", "recl"), tmp)
  v("projections pour 2 indicateurs", length(unique(proj$id)) == 2)
  v("colonnes d'intervalle presentes et cohérentes",
    all(c("borne_basse", "borne_haute") %in% names(proj)) &&
      all(proj$borne_basse[is.finite(proj$borne_basse)] <=
            proj$valeur[is.finite(proj$borne_basse)]))
  v("projection pec pour 2026 = 140",
    abs(proj$valeur[proj$id == "pec"] - 140) < 1e-6)
  
  anos <- detecter_anomalies_perimetre(slug, c("pec", "recl"), tmp)
  v("seule réclamations présente une anomalie", identical(unique(anos$id), "recl"))
  v("l'année signalee est 2025", identical(anos$annee[1], "2025"))
  v("anomalie_iqr propage et confirme (4 années disponibles)",
    isTRUE(anos$anomalie_iqr[1]))
  
  v("liste d'ids vide -> tableau vide",
    nrow(projeter_tendances_perimetre(slug, character(0), tmp)) == 0 &&
      nrow(detecter_anomalies_perimetre(slug, character(0), tmp)) == 0)

  cat("Anomalies sur une plage d'annees\n")
  v("plage 2024-2025 : le saut de 2025 reste signalé",
    identical(detecter_anomalies_perimetre(slug, c("pec", "recl"), tmp,
                                           annee_debut = "2024")$annee, "2025"))
  v("plage 2022-2024 : plus rien à signaler",
    nrow(detecter_anomalies_perimetre(slug, c("pec", "recl"), tmp,
                                      annee_fin = "2024")) == 0)
  v("plage d'une seule année (2025) : rien à comparer, rien de signalé",
    nrow(detecter_anomalies_perimetre(slug, c("pec", "recl"), tmp,
                                      annee_debut = "2025", annee_fin = "2025")) == 0)
  v("libellés du second signal : oui / non / non calculé",
    identical(substr(libelle_confirmation_iqr(c(TRUE, FALSE, NA)), 1, 3),
              c("oui", "non", "non")) &&
      grepl("moins de 4", libelle_confirmation_iqr(NA)))
  
  cat("Comparaison entre perimetres\n")
  ref_cmp <- nouveau_referentiel()
  ref_cmp <- ajouter_famille(ref_cmp, "sip", "SIP")
  for (code in c("a", "b", "c", "d", "e")) {
    ref_cmp <- ajouter_service(ref_cmp, "sip", code, paste("Service", toupper(code)))
  }
  valeurs_cmp <- c(a = 100, b = 105, c = 98, d = 102, e = 200)
  for (code in names(valeurs_cmp)) {
    slug_c <- slug_perimetre("sip", code)
    creer_annee(slug_c, "2025", tmp)
    enregistrer_annee(slug_c, "2025",
                      list(mesure("indic", "Indicateur", valeurs_cmp[[code]])),
                      "init", "moi", tmp)
  }
  
  cmp <- comparer_perimetres(ref_cmp, "indic", "2025", tmp)
  v("5 périmètres releves", nrow(cmp) == 5)
  
  disp_annee <- indicateurs_disponibles_annee(ref_cmp, "2025", tmp)
  v("indicateur repere chez les 5 périmètres", disp_annee$nb_perimetres[1] == 5)
  v("graphe_evolution faux quand aucun service ne l'a cochée",
    isFALSE(disp_annee$graphe_evolution[1]))
  
  # Un SEUL service coche la case : l'indicateur doit ressortir comme
  # affichable en évolution pour tout le monde (voir le commentaire
  # dans indicateurs_disponibles_annee).
  enregistrer_annee(slug_perimetre("sip", "a"), "2025",
                    list(mesure("indic", "Indicateur", 100, graphe_evolution = TRUE)),
                    "évolution cochée", "moi", tmp)
  disp_evo <- indicateurs_disponibles_annee(ref_cmp, "2025", tmp)
  v("graphe_evolution vrai dès qu'un seul service l'a cochée",
    isTRUE(disp_evo$graphe_evolution[disp_evo$id == "indic"]))
  v("aucun indicateur pour une année non renseignee",
    nrow(indicateurs_disponibles_annee(ref_cmp, "1999", tmp)) == 0)

  # Une année créée mais jamais renseignée ne compte pas : seule une
  # année avec un paramétrage enregistré peut servir de défaut.
  creer_annee(slug_perimetre("sip", "a"), "2030", tmp)
  v("dernière année renseignée = 2025 (2030 créée mais vide, ignorée)",
    identical(derniere_annee_renseignee(ref_cmp, tmp), "2025"))
  v("référentiel vide -> NA",
    is.na(derniere_annee_renseignee(nouveau_referentiel(), tmp)))
  unlink(chemin_perimetre(slug_perimetre("sip", "a"), "2030", tmp), recursive = TRUE)
  
  cat("Courbes pluriannuelles par service (series_comparees)\n")
  slug_a <- slug_perimetre("sip", "a")
  slug_b <- slug_perimetre("sip", "b")
  creer_annee(slug_a, "2024", tmp)
  enregistrer_annee(slug_a, "2024", list(mesure("indic", "Indicateur", 90)), "i", "m", tmp)
  creer_annee(slug_b, "2024", tmp)
  enregistrer_annee(slug_b, "2024", list(mesure("indic", "Indicateur", 95)), "i", "m", tmp)
  
  sc <- series_comparees(c(slug_a, slug_b), "indic", tmp)
  v("2 services x 2 années = 4 lignes", nrow(sc) == 4)
  v("slug present sur chaque ligne", all(c(slug_a, slug_b) %in% sc$slug))
  v("valeur 2024 de a correcte", sc$valeur[sc$slug == slug_a & sc$annee == "2024"] == 90)
  v("valeur 2025 de a correcte (déjà enregistree plus haut, 100)",
    sc$valeur[sc$slug == slug_a & sc$annee == "2025"] == 100)
  
  sc_plage <- series_comparees(c(slug_a, slug_b), "indic", tmp, annee_debut = "2025")
  v("plage d'années respectee", all(sc_plage$annee == "2025"))
  
  v("code inconnu -> tableau vide", nrow(series_comparees(c(slug_a, slug_b), "zzz", tmp)) == 0)
  v("liste de services vide -> tableau vide",
    nrow(series_comparees(character(0), "indic", tmp)) == 0)
  
  # Un service qui saute une année : la ligne correspondante doit
  # simplement être absente, sans decaler ni fausser les lignes des
  # autres années/services.
  ref_trou <- nouveau_referentiel()
  ref_trou <- ajouter_famille(ref_trou, "h", "H")
  ref_trou <- ajouter_service(ref_trou, "h", "p1", "P1")
  ref_trou <- ajouter_service(ref_trou, "h", "p2", "P2")
  s1 <- slug_perimetre("h", "p1"); s2 <- slug_perimetre("h", "p2")
  for (a in c("2023", "2024", "2025")) creer_annee(s1, a, tmp)
  enregistrer_annee(s1, "2023", list(mesure("x", "X", 10)), "i", "m", tmp)
  enregistrer_annee(s1, "2024", list(mesure("x", "X", 20)), "i", "m", tmp)
  enregistrer_annee(s1, "2025", list(mesure("x", "X", 30)), "i", "m", tmp)
  creer_annee(s2, "2023", tmp); creer_annee(s2, "2025", tmp)   # 2024 saute
  enregistrer_annee(s2, "2023", list(mesure("x", "X", 1)), "i", "m", tmp)
  enregistrer_annee(s2, "2025", list(mesure("x", "X", 3)), "i", "m", tmp)
  sc_trou <- series_comparees(c(s1, s2), "x", tmp)
  v("s1 a ses 3 années, s2 seulement 2 (le trou n'ajoute pas de ligne NA)",
    sum(sc_trou$slug == s1) == 3 && sum(sc_trou$slug == s2) == 2)
  v("aucune valeur de s2 en 2024", !("2024" %in% sc_trou$annee[sc_trou$slug == s2]))

  cat("Trous pour le tracé (completer_annees)\n")
  ct <- completer_annees(sc_trou, "slug")
  v("une ligne NA ajoutée pour s2 en 2024",
    sum(ct$slug == s2 & ct$annee == "2024") == 1 &&
      is.na(ct$valeur[ct$slug == s2 & ct$annee == "2024"]))
  v("s1, complet, reste inchangé", sum(ct$slug == s1) == 3 && !anyNA(ct$valeur[ct$slug == s1]))
  v("ordre chronologique dans chaque série",
    identical(ct$annee[ct$slug == s2], c("2023", "2024", "2025")))
  v("rien à compléter -> tableau identique",
    identical(nrow(completer_annees(sc_trou[sc_trou$slug == s1, ], "slug")), 3L))
  v("tableau vide -> tableau vide", nrow(completer_annees(sc_trou[0, ], "slug")) == 0)
  
  eco <- detecter_ecarts_perimetres(ref_cmp, "indic", "2025", tmp)
  v("mediane correcte (102)", abs(eco$mediane_pairs[1] - 102) < 1e-9)
  v("le périmètre e (200) est hors norme", eco$hors_norme[eco$slug == "sip__e"])
  v("les 4 autres ne le sont pas", sum(eco$hors_norme) == 1)
  v("ecart a la mediane correct pour e (~96.08%)",
    abs(eco$ecart_mediane_pct[eco$slug == "sip__e"] - 96.078431) < 1e-4)
  v("5 périmètres : message doux (echantillon encore petit), calcul quand même fait",
    nzchar(attr(eco, "message")) && !any(is.na(eco$hors_norme)))
  
  # Reproduction directe de la limite documentee au-dessus du code :
  # deux groupes nettement separes, avec seulement 4 périmètres, ne
  # font ressortir AUCUN signalement - vérifié ici, pas seulement dans
  # un commentaire.
  ref_2grp <- nouveau_referentiel()
  ref_2grp <- ajouter_famille(ref_2grp, "g", "G")
  for (code in c("p1", "p2", "p3", "p4")) ref_2grp <- ajouter_service(ref_2grp, "g", code, code)
  vals_2grp <- c(p1 = 50, p2 = 55, p3 = 500, p4 = 510)
  for (code in names(vals_2grp)) {
    s <- slug_perimetre("g", code)
    creer_annee(s, "2025", tmp)
    enregistrer_annee(s, "2025", list(mesure("v", "V", vals_2grp[[code]])), "init", "moi", tmp)
  }
  eco_2grp <- detecter_ecarts_perimetres(ref_2grp, "v", "2025", tmp)
  v("deux groupes separes a 4 périmètres : rien n'est signale (limite connue)",
    !any(eco_2grp$hors_norme))
  
  ref_petit <- ajouter_famille(nouveau_referentiel(), "x", "X")
  ref_petit <- ajouter_service(ref_petit, "x", "y", "Y")
  slug_petit <- slug_perimetre("x", "y")
  creer_annee(slug_petit, "2025", tmp)
  enregistrer_annee(slug_petit, "2025", list(mesure("indic", "Indicateur", 50)),
                    "init", "moi", tmp)
  eco_petit <- detecter_ecarts_perimetres(ref_petit, "indic", "2025", tmp)
  v("moins de 4 périmètres : message d'avertissement plutot qu'un calcul trompeur",
    nzchar(attr(eco_petit, "message")))
  v("aucun ecart calcule dans ce cas", all(is.na(eco_petit$hors_norme)))
  v("moins de 4 périmètres : les ecarts restent calcules (seul hors_norme est retenu)",
    all(c("ecart_moyenne_pct", "ecart_mediane_pct") %in% names(eco_petit)) &&
      any(is.finite(eco_petit$ecart_mediane_pct)))
  v("colonne moyenne_pairs présente des 5 périmètres",
    "moyenne_pairs" %in% names(eco) && all(is.finite(eco$moyenne_pairs)))
  
  # Le filtre doit RECALCULER la mediane sur le sous-ensemble, pas se
  # contenter de masquer des lignes : ici les deux périmètres du groupe
  # bas (50 et 55) donnent une mediane de 52.5, pas celle des quatre.
  eco_filtre <- detecter_ecarts_perimetres(ref_2grp, "v", "2025", tmp,
                                           slugs = c(slug_perimetre("g", "p1"),
                                                     slug_perimetre("g", "p2")))
  v("filtre par slugs : seuls les périmètres retenus restent",
    nrow(eco_filtre) == 2)
  v("filtre par slugs : la mediane est recalculee sur le sous-ensemble",
    abs(eco_filtre$mediane_pairs[1] - 52.5) < 1e-9)
  
  v("indicateur absent de tous les périmètres -> tableau vide",
    nrow(comparer_perimetres(ref_cmp, "zzz", "2025", tmp)) == 0)
  v("périmètre sans données pour cette année -> ignore, pas d'erreur",
    is.na(valeur_perimetre_annee("sip__inconnu", "indic", "2025", tmp)))
  
  cat("Regrouper plusieurs perimetres (vue Direction)\n")
  ref_dir <- nouveau_referentiel()
  ref_dir <- ajouter_famille(ref_dir, "amendes", "Amendes")
  for (code in c("p", "q", "r")) {
    ref_dir <- ajouter_service(ref_dir, "amendes", code, paste("Service", toupper(code)))
  }
  slug_p <- slug_perimetre("amendes", "p")
  slug_q <- slug_perimetre("amendes", "q")
  slug_r <- slug_perimetre("amendes", "r")
  
  for (s in c(slug_p, slug_q, slug_r)) creer_annee(s, "2023", tmp)
  enregistrer_annee(slug_p, "2023", list(mesure("mt", "Montant", 100)), "init", "moi", tmp)
  enregistrer_annee(slug_q, "2023", list(mesure("montant2", "Montant", 200)), "init", "moi", tmp)
  enregistrer_annee(slug_r, "2023", list(mesure("m", "Montant", 150)), "init", "moi", tmp)
  
  # 2024 : le service r ne renseigne pas cette année-la - la
  # consolidation doit continuer avec les deux autres, pas echouer.
  creer_annee(slug_p, "2024", tmp)
  creer_annee(slug_q, "2024", tmp)
  enregistrer_annee(slug_p, "2024", list(mesure("mt", "Montant", 110)), "maj", "moi", tmp)
  enregistrer_annee(slug_q, "2024", list(mesure("montant2", "Montant", 210)), "maj", "moi", tmp)
  
  slugs_dir <- c(slug_p, slug_q, slug_r)
  
  noms_dir <- noms_disponibles_perimetres(slugs_dir, tmp)
  v("le nom 'Montant', commun malgre des codes differents, est repere",
    "Montant" %in% noms_dir$nom)
  v("present chez les 3 services", noms_dir$nb_perimetres[noms_dir$nom == "Montant"] == 3)
  v("graphe_evolution faux quand aucun service ne l'a cochée",
    isFALSE(noms_dir$graphe_evolution[noms_dir$nom == "Montant"]))
  creer_annee(slug_r, "2025", tmp)
  enregistrer_annee(slug_r, "2025",
                    list(mesure("m", "Montant", 160, graphe_evolution = TRUE)),
                    "évolution cochée", "moi", tmp)
  v("graphe_evolution vrai dès qu'un seul service l'a cochée",
    isTRUE(noms_disponibles_perimetres(slugs_dir, tmp)$graphe_evolution[
      noms_disponibles_perimetres(slugs_dir, tmp)$nom == "Montant"]))
  unlink(chemin_perimetre(slug_r, "2025", tmp), recursive = TRUE)
  
  agr_somme <- agreger_perimetres(slugs_dir, "Montant", tmp, methode = "somme")
  v("2 années dans la consolidation", nrow(agr_somme) == 2)
  v("somme 2023 correcte malgre des codes tous differents (100+200+150=450)",
    abs(agr_somme$valeur[agr_somme$annee == "2023"] - 450) < 1e-9)
  v("somme 2024 avec seulement 2 services sur 3 (110+210=320)",
    abs(agr_somme$valeur[agr_somme$annee == "2024"] - 320) < 1e-9)
  v("nb_perimetres reflete la couverture reelle par année",
    agr_somme$nb_perimetres[agr_somme$annee == "2023"] == 3 &&
      agr_somme$nb_perimetres[agr_somme$annee == "2024"] == 2)
  
  agr_moy <- agreger_perimetres(slugs_dir, "Montant", tmp, methode = "moyenne")
  v("moyenne 2023 correcte (450/3=150)",
    abs(agr_moy$valeur[agr_moy$annee == "2023"] - 150) < 1e-9)
  v("moyenne 2024 correcte (320/2=160)",
    abs(agr_moy$valeur[agr_moy$annee == "2024"] - 160) < 1e-9)
  
  agr_plage <- agreger_perimetres(slugs_dir, "Montant", tmp, annee_debut = "2024")
  v("plage d'années respectee dans la consolidation", nrow(agr_plage) == 1 &&
      identical(agr_plage$annee[1], "2024"))
  
  v("indicateur inconnu -> tableau vide",
    nrow(agreger_perimetres(slugs_dir, "zzz", tmp)) == 0)
  v("liste de périmètres vide -> tableau vide",
    nrow(agreger_perimetres(character(0), "Montant", tmp)) == 0)
  v("nom vide -> tableau vide",
    nrow(agreger_perimetres(slugs_dir, "", tmp)) == 0)
  
  unlink(tmp, recursive = TRUE)
  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
