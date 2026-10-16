# =====================================================================
#  Moteur_V4.R  --  le calcul, et rien d'autre
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier : tout se teste dans la console.
#
#  Chargement   :  source("Moteur_V4.R")
#  Verification :  tester_moteur()
#
#  Un indicateur calcule est une CHAINE DE TERMES relies par des
#  operations, evaluee de gauche a droite comme une calculatrice de
#  poche, sans priorité entre + - x /. Chaque terme est soit un autre
#  indicateur, soit une valeur fixe. Le nombre de termes est libre.
#  Pour imposer une priorité, on crée un indicateur intermédiaire nommé
#  et on le réutilise comme terme : (A - B) / C devient
#  "ecart = A - B" puis "resultat = ecart / C".
#
#  Un indicateur calcule peut aussi être PILOTE : sa valeur simulee est
#  alors imposee par un curseur et sa formule n'est plus appliquee a la
#  simulation. Sa valeur de base, elle, reste toujours issue du calcul.
# =====================================================================


## ------------------------------------------------------------------ ##
##  1. REFERENTIELS                                                    ##
## ------------------------------------------------------------------ ##

# Vecteur nommé : à gauche ce que l'utilisateur voit, à droite le code
# interne. Changer un libellé d'affichage ne rend donc aucune formule
# enregistree invalide.
OPERATIONS <- c("+" = "add", "-" = "sub", "x" = "mul", "/" = "div")


## ------------------------------------------------------------------ ##
##  2. FONCTIONS DE SECURITE                                           ##
## ------------------------------------------------------------------ ##

# Lit une valeur numérique douteuse. Les trois tests sont dans cet ordre
# precis : le || s'arrete des qu'une condition est vraie, donc is.null
# doit passer en premier, sinon is.finite(NULL) declenche l'erreur
# "argument is of length zero" qu'on cherche justement a eviter.
nb <- function(x, defaut) {
  if (is.null(x) || length(x) != 1 || !is.finite(x)) defaut else as.numeric(x)
}

# Mise en forme a la francaise. "--" plutot qu'une case vide : dans un
# tableau de bord, une case vide se confond avec un oubli.
fmt <- function(x, dec = 2) {
  if (length(x) != 1 || !is.finite(x)) return("--")
  formatC(round(x, dec), format = "f", digits = dec,
          big.mark = " ", decimal.mark = ",")
}

# Verifie qu'une chaîne est bien un code couleur HTML. Toute saisie
# incorrecte retombe sur la couleur par defaut plutot que de casser le
# graphique : l'utilisateur tape dans un champ libre, il tapera un jour
# "bleu" ou "#GGGGGG".
couleur_valide <- function(x, defaut = "#17548C") {
  x <- as.character(x)
  if (length(x) != 1 || is.na(x) ||
      !grepl("^#([0-9A-Fa-f]{6}|[0-9A-Fa-f]{3})$", x)) return(defaut)
  x
}

# Un identifiant d'indicateur valide : une lettre pour commencer, puis
# lettres, chiffres ou soulignes. C'est le même format que celui déjà
# appliqué dans le formulaire manuel de création d'un indicateur -
# cette fonction le rend reutilisable ailleurs (par exemple par le
# module d'import), au lieu de le laisser duplique en ligne dans le
# code Shiny.
valider_id_indicateur <- function(id) {
  id <- as.character(id)
  length(id) == 1 && !is.na(id) && nzchar(id) &&
    grepl("^[A-Za-z][A-Za-z0-9_]*$", id)
}


## ------------------------------------------------------------------ ##
##  3. OPERATIONS ELEMENTAIRES                                         ##
## ------------------------------------------------------------------ ##

# Operation entre deux nombres.
# La division par zero renvoie NA et non Inf : Inf se propage en silence
# et produit un chiffre plausible mais faux, NA contamine visiblement
# toute la chaîne. Dans un contexte d'audit, une valeur manquante vaut
# mieux qu'une valeur fausse.
operer <- function(operation, a, b) {
  if (length(a) != 1 || length(b) != 1) return(NA_real_)
  if (!is.finite(a) || !is.finite(b)) return(NA_real_)
  if (identical(operation, "add")) return(a + b)
  if (identical(operation, "sub")) return(a - b)
  if (identical(operation, "mul")) return(a * b)
  if (identical(operation, "div")) return(if (b == 0) NA_real_ else a / b)
  NA_real_
}


## ------------------------------------------------------------------ ##
##  4. LA CONFIGURATION                                                ##
## ------------------------------------------------------------------ ##

# L'outil demarre vide : aucun indicateur n'est livre d'avance.
# L'utilisateur crée les siens dans l'interface, et ils sont conservés
# dans l'historique des versions.
#
# Un indicateur est une liste :
#   id          identifiant technique, il ne change jamais. Il sert a
#               construire les noms d'entrees (paste0("sld_", id)) et a
#               ecrire les formules.
#   nom         libellé affiche, modifiable a tout moment
#   type        "saisie" ou "calcule"
#   valeur      pour une saisie : la VALEUR DE BASE, celle qui sert de
#               point de comparaison dans les graphiques
#   termes      pour un calcul : la liste des termes
#   operations  pour un calcul : les operations qui les relient
#               (toujours une de moins que le nombre de termes)
#   pilotable   pour un calcul : TRUE si un curseur impose sa valeur
#   couleur     code HTML de la barre de simulation de son graphique
#   curseurs    VECTEUR des identifiants dont les curseurs s'affichent
#               a gauche de son graphique
INDICATEURS <- list()


# Constructeurs : ils garantissent qu'un objet créé ici a toujours tous
# ses champs. Le code appelant n'a plus a s'en soucier.

mesure <- function(id, nom, valeur = 0,
                   couleur = "#17548C",
                   graphe_simulation = FALSE, graphe_evolution = FALSE,
                   curseur_actif = TRUE, curseur_slider = TRUE,
                   curseur_pas = NA_real_) {
  list(id = as.character(id), nom = as.character(nom), type = "saisie",
       valeur = nb(valeur, 0),
       couleur = couleur_valide(couleur),
       graphe_simulation = isTRUE(graphe_simulation),
       graphe_evolution = isTRUE(graphe_evolution),
       curseur_actif = isTRUE(curseur_actif),
       curseur_slider = isTRUE(curseur_slider),
       curseur_pas = nb(curseur_pas, NA_real_))
}

terme_indicateur <- function(id) {
  list(genre = "indicateur", id = as.character(id))
}

terme_constante <- function(valeur) {
  list(genre = "constante", valeur = nb(valeur, 0))
}

calcul <- function(id, nom, termes, operations,
                   couleur = "#17548C",
                   pilotable = FALSE,
                   graphe_simulation = FALSE, graphe_evolution = FALSE,
                   curseur_slider = TRUE, curseur_pas = NA_real_) {
  stopifnot(length(termes) >= 2,
            length(operations) == length(termes) - 1)
  list(id = as.character(id), nom = as.character(nom), type = "calcule",
       termes = termes, operations = as.character(operations),
       couleur = couleur_valide(couleur),
       pilotable = isTRUE(pilotable),
       graphe_simulation = isTRUE(graphe_simulation),
       graphe_evolution = isTRUE(graphe_evolution),
       curseur_slider = isTRUE(curseur_slider),
       curseur_pas = nb(curseur_pas, NA_real_))
}


# Les valeurs de base de la configuration courante.
#
# Une FONCTION et non une variable : la configuration change en cours de
# session, donc la reponse change aussi. Une variable calculee une fois
# au chargement serait fausse des le premier ajout d'indicateur.
valeurs_de_base <- function(indicateurs) {
  v <- list()
  for (i in indicateurs) {
    if (identical(i$type, "saisie")) {
      x <- suppressWarnings(as.numeric(i$valeur))
      v[[i$id]] <- if (is.finite(x)) x else 0
    }
  }
  v
}

# Est-ce que cet indicateur présente lui-même un curseur ? Une mesure,
# sauf si on l'a explicitement décochée dans son formulaire ; un
# calcul, seulement s'il est marqué pilotable. Un seul endroit pour
# cette règle, réutilisée partout où la question se pose - jamais
# redemande a la main a deux endroits differents.
a_curseur_propre <- function(ind) {
  if (is.null(ind)) return(FALSE)
  if (identical(ind$type, "saisie")) return(!isFALSE(ind$curseur_actif))
  isTRUE(ind$pilotable)
}

# Identifiants des indicateurs qui recoivent un curseur : les mesures
# qui n'ont pas ete explicitement decochees, plus les calculs
# declares pilotables.
indicateurs_pilotes <- function(indicateurs) {
  ids <- character(0)
  for (i in indicateurs) {
    if (a_curseur_propre(i)) ids <- c(ids, i$id)
  }
  ids
}

# Les identifiants PILOTABLES dont le curseur influence reellement la
# valeur simulee de l'indicateur "id" - c'est-a-dire les curseurs
# "utiles" a afficher a côté de son graphique.
#
# La règle qui compte : un indicateur calcule PILOTE court-circuite sa
# propre formule (voir calculer_tout - saisies[[id]] remplace le calcul
# entier). Bouger un curseur sous un nœud pilote n'a donc AUCUN effet
# sur ce graphique : la fonction s'arrête à chaque nœud qui présente
# son propre curseur et ne descend jamais dans ses propres termes. Elle
# continue de descendre uniquement a travers les calculs NON pilotes,
# jusqu'a trouver les vrais leviers.
#
# Une mesure explicitement decochee (curseur_actif = FALSE) est une
# feuille sans rien a proposer : elle n'a pas de formule a explorer, on
# s'arrete la sans rien ajouter au resultat.
curseurs_utiles <- function(id, indicateurs) {
  ind <- Find(function(i) identical(i$id, id), indicateurs)
  if (is.null(ind)) return(character(0))

  if (a_curseur_propre(ind)) return(id)
  if (identical(ind$type, "saisie")) return(character(0))

  vus <- character(0)
  explorer <- function(id2) {
    if (id2 %in% vus) return(invisible())   # anti-boucle si un cycle existe
    ind2 <- Find(function(i) identical(i$id, id2), indicateurs)
    if (is.null(ind2)) return(invisible())
    if (a_curseur_propre(ind2)) {
      vus <<- c(vus, id2)
      return(invisible())
    }
    if (identical(ind2$type, "saisie")) return(invisible())
    for (t in ind2$termes) {
      if (identical(t$genre, "indicateur") && !is.null(t$id)) explorer(t$id)
    }
  }
  for (t in ind$termes) {
    if (identical(t$genre, "indicateur") && !is.null(t$id)) explorer(t$id)
  }
  unique(vus)
}

# Borne haute proposee pour le curseur d'un indicateur.
# Le cas valeur = 0 doit être traite : un sliderInput avec min = 0 et
# max = 0 provoque une erreur. C'est le genre de cas limite qui n'arrive
# jamais pendant les tests et toujours en production.
borne_curseur <- function(valeur, facteur = 2) {
  x <- suppressWarnings(as.numeric(valeur))
  if (!is.finite(x) || x == 0) return(100)
  abs(x) * facteur
}

# Pas du curseur d'un indicateur : le pas choisi à la main dans le
# formulaire s'il existe, sinon environ 200 crans sur toute la course,
# arrondi à deux chiffres significatifs. Une seule fonction, utilisée à
# la fois pour CONSTRUIRE la glissière et pour INTERPRÉTER ce qu'elle
# renvoie : si les deux calculs divergeaient, la tolérance de
# mouvement_curseur() ne correspondrait plus à la glissière affichée.
pas_curseur <- function(pas_manuel, borne) {
  p <- suppressWarnings(as.numeric(pas_manuel))
  pas <- if (length(p) == 1 && is.finite(p) && p > 0) p else signif(borne / 200, 2)
  if (length(pas) != 1 || !is.finite(pas) || pas <= 0) pas <- 0.01
  pas
}

# Une glissière ne peut afficher qu'un multiple de son pas : à sa
# création, elle ARRONDIT la valeur qu'on lui donne (127,77 devient
# 127,8 avec un pas de 0,1) et renvoie cette valeur arrondie au serveur.
# Sans précaution, le serveur prend cet arrondi pour un geste de
# l'utilisateur, et la simulation s'écarte de la base sans que personne
# n'ait rien touché.
#
# Un vrai geste déplace la glissière d'au moins un cran entier, alors
# qu'un arrondi la décale d'au plus un demi-cran : c'est ce qui permet
# de les distinguer. TRUE seulement si l'écart dépasse un demi-pas.
mouvement_curseur <- function(nouvelle, courante, pas) {
  if (length(nouvelle) != 1 || length(courante) != 1 ||
      !is.finite(nouvelle) || !is.finite(courante)) return(FALSE)
  tol <- if (length(pas) == 1 && is.finite(pas) && pas > 0) pas / 2 else 0
  abs(nouvelle - courante) > tol + 1e-9
}


## ------------------------------------------------------------------ ##
##  5. LE MOTEUR                                                       ##
## ------------------------------------------------------------------ ##

# Calcule la valeur de tous les indicateurs.
#   indicateurs : la liste de configuration
#   saisies     : liste nommee id -> valeur courante des curseurs
#   pilotes     : identifiants dont la valeur est imposee par un curseur
# Renvoie un vecteur nommé : v[["k"]] donne la valeur de k.
#
# Les indicateurs calcules sont resolus par PASSES SUCCESSIVES : a chaque
# tour on calcule tout ce qui est calculable avec ce qu'on sait déjà.
# Quand un tour n'apporte plus rien, on s'arrete.
#
# Deux conséquences importantes :
#   - l'ordre de la liste n'a aucune importance, l'utilisateur peut
#     creer ses indicateurs dans n'importe quel ordre
#   - un cycle (x depend de y, y depend de x) laisse les indicateurs
#     concernes a NA au lieu de faire planter l'application
calculer_tout <- function(indicateurs, saisies = list(),
                          pilotes = character(0)) {

  n <- length(indicateurs)
  # Le cas "aucun indicateur" est le cas de demarrage normal, plus une
  # curiosite. Il renvoie un vecteur vide mais bien type, pour que le
  # code appelant n'ait aucun cas particulier a traiter.
  if (n == 0) return(stats::setNames(numeric(0), character(0)))

  ids    <- vapply(indicateurs, function(i) i$id, character(1))
  v      <- stats::setNames(rep(NA_real_, n), ids)
  resolu <- stats::setNames(rep(FALSE, n), ids)
  # resolu : le vecteur d'état qui memorise ce qui est déjà connu. Sans
  # lui, impossible de savoir si un terme est disponible, ni de
  # distinguer "pas encore calcule" de "calcule et vaut NA".

  # --- 1er temps : les mesures, connues d'emblee --------------------
  for (i in indicateurs) {
    if (identical(i$type, "saisie")) {
      x <- saisies[[i$id]]
      # Valeur absente ou invalide : on retombe sur la valeur de base.
      if (is.null(x) || length(x) != 1 || !is.finite(x)) x <- as.numeric(i$valeur)
      v[[i$id]] <- nb(x, 0)
      resolu[[i$id]] <- TRUE
    }
  }

  # --- 2e temps : les calculs, par passes jusqu'a stabilisation -----
  for (passe in seq_len(n + 1)) {
    avance <- FALSE

    for (i in indicateurs) {
      if (identical(i$type, "calcule") && !resolu[[i$id]]) {

        # Un calcul pilote court-circuite sa propre formule : sa valeur
        # est celle du curseur, sans dependre de ses termes. C'est ce
        # qui permet de demander "et si ce taux valait 95 ?".
        if (i$id %in% pilotes) {
          x <- saisies[[i$id]]
          if (!is.null(x) && length(x) == 1 && is.finite(x)) {
            v[[i$id]] <- as.numeric(x)
            resolu[[i$id]] <- TRUE
            avance <- TRUE
            next
          }
        }

        # Tous les termes de type "indicateur" sont-ils disponibles ?
        pret <- TRUE
        for (t in i$termes) {
          if (identical(t$genre, "indicateur")) {
            if (is.null(t$id) || !(t$id %in% ids) || !resolu[[t$id]]) {
              pret <- FALSE
              break
            }
          }
        }

        if (pret) {
          vals_termes <- vapply(i$termes, function(t) {
            if (identical(t$genre, "constante")) nb(t$valeur, NA_real_)
            else v[[t$id]]
          }, numeric(1))

          # Evaluation de gauche a droite, sans priorité.
          acc <- vals_termes[1]
          for (k in seq_along(i$operations)) {
            acc <- operer(i$operations[k], acc, vals_termes[k + 1])
          }

          v[[i$id]] <- acc
          resolu[[i$id]] <- TRUE
          avance <- TRUE
        }
      }
    }

    if (!avance) break
  }

  v
}


## ------------------------------------------------------------------ ##
##  5bis. RESOUDRE A L'ENVERS                                          ##
## ------------------------------------------------------------------ ##
#
#  "Je veux que cet indicateur calcule atteigne 95 - quelle valeur me
#  faut-il pour cette mesure precise, toutes les autres restant a leur
#  valeur actuelle ?" C'est de l'algebre pure sur la chaîne de termes
#  déjà en place, jamais une estimation statistique : le même calcul
#  qu'un humain ferait à la main en isolant l'inconnue, appliqué
#  automatiquement.
#
#  Limite assumee : ne resout qu'UN SEUL terme a la fois. Avec
#  plusieurs inconnues simultanees, il faudrait choisir laquelle
#  privilegier - un choix que l'outil ne doit pas faire a la place de
#  l'utilisateur.

# Inverse une operation elementaire : "a op b = resultat", connaissant
# resultat et l'un des deux operandes, retrouve l'autre.
#   position_connue = "a" -> l'operande connu est le premier, on cherche b
#   position_connue = "b" -> l'operande connu est le second, on cherche a
inverser_operation <- function(op, connu, resultat, position_connue = c("a", "b")) {
  position_connue <- match.arg(position_connue)
  if (length(connu) != 1 || length(resultat) != 1 ||
      !is.finite(connu) || !is.finite(resultat)) return(NA_real_)

  if (position_connue == "a") {
    # a op b = resultat, a est connu -> chercher b
    switch(op,
      add = resultat - connu,
      sub = connu - resultat,
      mul = if (connu == 0) NA_real_ else resultat / connu,
      # connu / b = resultat : si connu vaut 0, le quotient vaut 0 (ou
      # n'existe pas) quel que soit b - aucune solution pour un resultat
      # non nul. Sans ce garde-fou, la formule renvoyait b = 0, soit 0/0.
      div = if (resultat == 0 || connu == 0) NA_real_ else connu / resultat,
      NA_real_)
  } else {
    # a op b = resultat, b est connu -> chercher a
    switch(op,
      add = resultat - connu,
      sub = resultat + connu,
      mul = if (connu == 0) NA_real_ else resultat / connu,
      div = resultat * connu,
      NA_real_)
  }
}

# Remonte une CHAINE d'operations a l'envers : sachant le resultat
# final d'une suite d'operations dont le second operande (b) est connu
# a chaque étape, retrouve la valeur de depart. Utilisee pour "sauter
# par-dessus" toutes les étapes qui suivent la position qu'on cherche a
# resoudre.
inverser_suffixe <- function(operations_suffixe, termes_suffixe, valeur_finale) {
  v <- valeur_finale
  n <- length(operations_suffixe)
  if (n == 0) return(v)
  for (i in rev(seq_len(n))) {
    v <- inverser_operation(operations_suffixe[i], termes_suffixe[i], v, "b")
    if (!is.finite(v)) return(NA_real_)
  }
  v
}

# Resout la valeur que doit prendre le terme a la position donnee pour
# que la chaîne entière produise valeur_cible, tous les AUTRES termes
# restant a la valeur fournie dans "valeurs" (celle a la position
# recherchee est ignoree, puisque c'est justement l'inconnue).
resoudre_terme <- function(operations, valeurs, position, valeur_cible) {
  n <- length(valeurs)
  if (position < 1 || position > n || length(operations) != n - 1) {
    return(list(ok = FALSE, valeur = NA_real_,
               message = "Position ou nombre de termes incoherent."))
  }
  if (!is.finite(valeur_cible)) {
    return(list(ok = FALSE, valeur = NA_real_, message = "Valeur cible invalide."))
  }

  if (position == 1) {
    # Le premier terme EST l'accumulateur de depart : inverser la
    # chaîne entière, avec les termes 2..n comme operandes connus.
    resultat <- inverser_suffixe(operations, valeurs[-1], valeur_cible)
  } else {
    # Accumulateur juste AVANT de combiner avec le terme recherche,
    # construit avec les termes fixes 1..position-1.
    acc <- valeurs[1]
    if (position > 2) {
      for (j in 2:(position - 1)) acc <- operer(operations[j - 1], acc, valeurs[j])
    }
    if (!is.finite(acc)) {
      return(list(ok = FALSE, valeur = NA_real_,
                 message = "Impossible de resoudre : un calcul intermediaire est indetermine."))
    }

    # Ce qui se passe APRES avoir combine avec le terme recherche,
    # avec les termes fixes position+1..n.
    suffixe_ops    <- if (position < n) operations[position:(n - 1)] else character(0)
    suffixe_termes <- if (position < n) valeurs[(position + 1):n] else numeric(0)
    acc_apres <- inverser_suffixe(suffixe_ops, suffixe_termes, valeur_cible)
    if (!is.finite(acc_apres)) {
      return(list(ok = FALSE, valeur = NA_real_,
                 message = "Impossible de resoudre : division par zero rencontree."))
    }

    resultat <- inverser_operation(operations[position - 1], acc, acc_apres, "a")
  }

  if (!is.finite(resultat)) {
    return(list(ok = FALSE, valeur = NA_real_,
               message = "Impossible de resoudre : division par zero rencontree."))
  }
  list(ok = TRUE, valeur = resultat, message = "")
}

# Point d'entree côté indicateur : "pour que ind atteigne valeur_cible,
# que doit valoir la mesure id_terme_cible ?" - "valeurs" est le
# vecteur nommé que renvoie calculer_tout(), donc les valeurs
# actuellement utilisees par la formule.
#
# Ne resout que pour un terme de type "indicateur" (une mesure ou un
# autre calcul référence dans la formule) : une constante ecrite dans
# la formule n'est pas un levier ajustable, resoudre sa valeur n'aurait
# aucun sens pratique.
resoudre_pour_cible <- function(ind, valeurs, valeur_cible, id_terme_cible) {
  if (!identical(ind$type, "calcule")) {
    return(list(ok = FALSE, valeur = NA_real_,
               message = "Cet indicateur n'est pas un calcul."))
  }
  positions <- which(vapply(ind$termes, function(t) {
    identical(t$genre, "indicateur") && identical(t$id, id_terme_cible)
  }, logical(1)))
  if (length(positions) == 0) {
    return(list(ok = FALSE, valeur = NA_real_,
               message = paste0('"', id_terme_cible, '" n\'apparait pas dans la formule.')))
  }
  if (length(positions) > 1) {
    return(list(ok = FALSE, valeur = NA_real_,
               message = paste0('"', id_terme_cible, '" apparait plusieurs fois dans la ',
                                "formule : impossible de savoir laquelle resoudre.")))
  }

  valeurs_termes <- vapply(ind$termes, function(t) {
    if (identical(t$genre, "constante")) as.numeric(t$valeur)
    else { x <- valeurs[[t$id]]; if (is.null(x)) NA_real_ else as.numeric(x) }
  }, numeric(1))

  resoudre_terme(ind$operations, valeurs_termes, positions[1], valeur_cible)
}


## ------------------------------------------------------------------ ##
##  6. VERIFICATION DES DEPENDANCES                                    ##
## ------------------------------------------------------------------ ##

# Codes des indicateurs calcules qui s'appuient sur l'identifiant donne.
# Sert a refuser une suppression qui casserait une formule.
#
# Renvoie un vecteur et non TRUE/FALSE : l'interface peut ainsi afficher
# la liste exacte des formules concernees, donc dire quoi corriger.
dependances <- function(id, indicateurs) {
  dep <- character(0)
  for (i in indicateurs) {
    if (identical(i$type, "calcule")) {
      refs <- vapply(i$termes, function(t) {
        if (identical(t$genre, "indicateur")) t$id else NA_character_
      }, character(1))
      if (id %in% refs) dep <- c(dep, i$id)
    }
  }
  dep
}

# Identifiants designes par une formule mais qui n'existent pas (ou
# plus) dans la configuration. Utile pour signaler un parametrage
# incohérent apres une restauration de version.
references_cassees <- function(indicateurs) {
  ids <- vapply(indicateurs, function(i) i$id, character(1))
  casse <- character(0)
  for (i in indicateurs) {
    if (identical(i$type, "calcule")) {
      for (t in i$termes) {
        if (identical(t$genre, "indicateur") && !is.null(t$id) &&
            !(t$id %in% ids)) {
          casse <- c(casse, t$id)
        }
      }
    }
  }
  unique(casse)
}


## ------------------------------------------------------------------ ##
##  7. LECTURE DES FORMULES                                            ##
## ------------------------------------------------------------------ ##

# Deux versions, parce qu'il y a deux publics : le code sert a la
# machine, le libellé sert a l'humain, et les deux vivent côte à côte.

# Version courte, avec les codes :  "g / h x 100"
formule_texte <- function(ind) {
  if (identical(ind$type, "saisie")) return("valeur saisie")
  morceaux <- vapply(ind$termes, function(t) {
    if (identical(t$genre, "constante")) format(t$valeur) else t$id
  }, character(1))
  txt <- morceaux[1]
  for (k in seq_along(ind$operations)) {
    op <- names(OPERATIONS)[match(ind$operations[k], OPERATIONS)]
    txt <- paste(txt, op, morceaux[k + 1])
  }
  txt
}

# Version longue, avec les libellés métier :
# "Taux qualite = PEC nettes / PEC totales x 100"
formule_libelle <- function(ind, indicateurs) {
  nom_de <- function(id) {
    for (i in indicateurs) if (identical(i$id, id)) return(i$nom)
    # Le "[introuvable]" est volontaire : si une formule pointe vers un
    # indicateur supprime, tu veux le voir a l'écran, pas le decouvrir
    # six mois plus tard.
    paste0("[", id, " introuvable]")
  }
  if (identical(ind$type, "saisie")) return(paste(ind$nom, "= valeur saisie"))
  morceaux <- vapply(ind$termes, function(t) {
    if (identical(t$genre, "constante")) format(t$valeur) else nom_de(t$id)
  }, character(1))
  txt <- morceaux[1]
  for (k in seq_along(ind$operations)) {
    op <- names(OPERATIONS)[match(ind$operations[k], OPERATIONS)]
    txt <- paste(txt, op, morceaux[k + 1])
  }
  paste(ind$nom, "=", txt)
}


## ------------------------------------------------------------------ ##
##  8. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

# Configuration de test, definie ici et nulle part ailleurs.
#
# Un test ne doit jamais dependre des donnees de production : sinon le
# jour ou l'utilisateur supprime un indicateur, tes tests echouent sans
# qu'aucun bug n'ait ete introduit. C'est pour ca que cette fixture
# existe alors que INDICATEURS est vide.
config_test <- function() {
  list(
    mesure("a", "Mesure A", 4500),
    mesure("b", "Mesure B", 50),
    mesure("g", "Mesure G", 850),
    mesure("h", "Mesure H", 1000),
    calcul("c", "Ratio C",
           list(terme_indicateur("a"), terme_indicateur("b")),
           c("div")),
    calcul("i", "Taux I",
           list(terme_indicateur("g"), terme_indicateur("h"),
                terme_constante(100)),
           c("div", "mul")),
    calcul("k", "Indicateur K",
           list(terme_indicateur("c"), terme_indicateur("i"),
                terme_constante(100)),
           c("mul", "div"))
  )
}

tester_moteur <- function() {
  total <- 0
  reussis <- 0

  verifier <- function(intitule, obtenu, attendu) {
    total <<- total + 1
    ok <- if (is.na(attendu)) is.na(obtenu)
          else is.finite(obtenu) && abs(obtenu - attendu) < 1e-9
    if (ok) reussis <<- reussis + 1
    cat(if (ok) "  OK    " else "  ECHEC ", intitule, "\n", sep = "")
  }

  booleen <- function(intitule, condition) {
    total <<- total + 1
    if (isTRUE(condition)) reussis <<- reussis + 1
    cat(if (isTRUE(condition)) "  OK    " else "  ECHEC ", intitule, "\n", sep = "")
  }

  cat("Operations elementaires\n")
  verifier("10 / 2 = 5",              operer("div", 10, 2), 5)
  verifier("10 / 0 = NA",             operer("div", 10, 0), NA)
  verifier("3 x 4 = 12",              operer("mul", 3, 4), 12)
  verifier("7 - 2 = 5",               operer("sub", 7, 2), 5)
  verifier("2 + 3 = 5",               operer("add", 2, 3), 5)
  verifier("operation inconnue = NA", operer("xyz", 1, 2), NA)

  cfg  <- config_test()
  base <- valeurs_de_base(cfg)

  cat("Valeurs de base\n")
  booleen("4 mesures detectees",      length(base) == 4)
  booleen("les calculs sont exclus",  is.null(base[["c"]]))
  verifier("base de a = 4500",        base[["a"]], 4500)

  cat("Chaine de calcul\n")
  v <- calculer_tout(cfg, base)
  verifier("c = 90",   v[["c"]], 90)
  verifier("i = 85",   v[["i"]], 85)
  verifier("k = 76.5", v[["k"]], 76.5)

  cat("Simulation : une valeur s'ecarte de sa base\n")
  sim <- base
  sim[["a"]] <- 5400          # +20 %
  w <- calculer_tout(cfg, sim)
  verifier("c passe a 108",  w[["c"]], 108)
  verifier("k suit a 91.8",  w[["k"]], 91.8)
  verifier("i ne bouge pas", w[["i"]], 85)
  booleen("la base est intacte", identical(base[["a"]], 4500))

  cat("Robustesse\n")
  booleen("config vide -> vecteur vide",
          length(calculer_tout(list(), list())) == 0)
  booleen("valeurs de base d'une config vide",
          length(valeurs_de_base(list())) == 0)
  x <- calculer_tout(cfg, rev(base))
  verifier("ordre des valeurs sans effet", x[["k"]], 76.5)
  y <- calculer_tout(rev(cfg), base)
  verifier("ordre des indicateurs sans effet", y[["k"]], 76.5)

  z <- base
  z[["b"]] <- 0
  zz <- calculer_tout(cfg, z)
  verifier("b = 0 donne c = NA", zz[["c"]], NA)
  # Le test le plus important du lot : une erreur en amont ne doit pas
  # produire un chiffre plausible mais faux a l'arrivee.
  verifier("b = 0 propage k = NA", zz[["k"]], NA)

  cat("Chaine longue\n")
  cfg2 <- c(cfg, list(
    calcul("m", "Chaine de 4 termes",
           list(terme_indicateur("a"), terme_indicateur("b"),
                terme_constante(2), terme_constante(10)),
           c("div", "mul", "sub"))
  ))
  # 4500 / 50 = 90, x 2 = 180, - 10 = 170
  verifier("4 termes evalues de gauche a droite",
           calculer_tout(cfg2, valeurs_de_base(cfg2))[["m"]], 170)

  cat("Pilotage d'un indicateur calcule\n")
  cfg_p <- cfg
  for (k in seq_along(cfg_p)) {
    if (identical(cfg_p[[k]]$id, "c")) cfg_p[[k]]$pilotable <- TRUE
  }
  booleen("c devient pilotable",
          identical(indicateurs_pilotes(cfg_p), c("a", "b", "g", "h", "c")))
  forced <- base
  forced[["c"]] <- 200
  fp <- calculer_tout(cfg_p, forced, indicateurs_pilotes(cfg_p))
  verifier("c force a 200",           fp[["c"]], 200)
  # k = c x i / 100 = 200 x 85 / 100 = 170
  verifier("k suit la valeur forcee", fp[["k"]], 170)
  booleen("sans pilotage, c reste calcule",
          abs(calculer_tout(cfg_p, forced)[["c"]] - 90) < 1e-9)

  cat("Curseurs utiles a un graphique\n")
  cfg_cu <- list(
    mesure("m1", "Mesure 1", 10), mesure("m2", "Mesure 2", 20),
    mesure("m3", "Mesure 3", 5),  mesure("m4", "Mesure 4", 99),
    calcul("b", "B", list(terme_indicateur("m1"), terme_indicateur("m2")), c("add")),
    calcul("c", "C", list(terme_indicateur("m4"), terme_constante(2)), c("div"),
           pilotable = TRUE),
    calcul("a", "A", list(terme_indicateur("b"), terme_indicateur("c"),
                          terme_indicateur("m3")), c("add", "add"))
  )
  booleen("une mesure renvoie son propre code",
          identical(curseurs_utiles("m1", cfg_cu), "m1"))
  booleen("un calcul pilote renvoie son propre code, pas ses termes",
          identical(curseurs_utiles("c", cfg_cu), "c"))
  booleen("un calcul simple renvoie les mesures qu'il utilise",
          setequal(curseurs_utiles("b", cfg_cu), c("m1", "m2")))
  res_a <- curseurs_utiles("a", cfg_cu)
  booleen("le calcul pilote bloque l'exploration de ses propres termes",
          setequal(res_a, c("m1", "m2", "c", "m3")) && !("m4" %in% res_a))
  booleen("identifiant inconnu -> rien",
          length(curseurs_utiles("zzz", cfg_cu)) == 0)

  cat("Mesure sans curseur (opt-out explicite)\n")
  cfg_opt <- c(cfg_cu, list(
    mesure("m5", "Mesure 5", 7, curseur_actif = FALSE),
    calcul("d", "D", list(terme_indicateur("m5"), terme_indicateur("m1")), c("add"))
  ))
  booleen("mesure par defaut : curseur actif (retro-compatibilite)",
          a_curseur_propre(mesure("x", "X", 1)))
  booleen("mesure explicitement decochee : pas de curseur propre",
          !a_curseur_propre(mesure("x", "X", 1, curseur_actif = FALSE)))
  booleen("exclue de indicateurs_pilotes()",
          !("m5" %in% indicateurs_pilotes(cfg_opt)))
  booleen("les autres mesures restent pilotables",
          all(c("m1", "m2", "m3", "m4") %in% indicateurs_pilotes(cfg_opt)))
  booleen("curseurs_utiles sur la mesure elle-meme -> rien a proposer",
          length(curseurs_utiles("m5", cfg_opt)) == 0)
  res_d <- curseurs_utiles("d", cfg_opt)
  booleen("un calcul qui en depend l'exclut, sans planter",
          setequal(res_d, "m1") && !("m5" %in% res_d))

  cat("Glissiere et pas manuel du curseur\n")
  m_defaut <- mesure("y", "Y", 1)
  booleen("glissiere affichee par defaut (retro-compatibilite)",
          isTRUE(m_defaut$curseur_slider))
  booleen("pas manuel absent par defaut (NA = automatique)",
          is.na(m_defaut$curseur_pas))
  m_sans_glissiere <- mesure("y2", "Y2", 1, curseur_slider = FALSE, curseur_pas = 250)
  booleen("glissiere desactivable", !isTRUE(m_sans_glissiere$curseur_slider))
  booleen("pas manuel conservé", identical(m_sans_glissiere$curseur_pas, 250))
  c_pas <- calcul("z", "Z", list(terme_indicateur("y"), terme_constante(2)), c("mul"),
                 pilotable = TRUE, curseur_slider = FALSE, curseur_pas = 0.5)
  booleen("reglages aussi disponibles sur un calcul pilotable",
          !isTRUE(c_pas$curseur_slider) && identical(c_pas$curseur_pas, 0.5))

  cat("Bornes de curseur\n")
  verifier("base 4500 -> borne 9000", borne_curseur(4500), 9000)
  verifier("base 0 -> borne 100",     borne_curseur(0),    100)
  verifier("base NA -> borne 100",    borne_curseur(NA),   100)

  cat("Pas et mouvement de curseur\n")
  verifier("pas automatique : 200 crans, 2 chiffres", pas_curseur(NA, 255.54), 1.3)
  verifier("pas manuel prioritaire",                  pas_curseur(250, 9000), 250)
  verifier("pas manuel absent (NULL) -> automatique", pas_curseur(NULL, 100), 0.5)
  verifier("pas manuel négatif -> automatique",       pas_curseur(-1, 100), 0.5)
  booleen("arrondi au pas (127,77 -> 127,8) : pas un mouvement",
          !mouvement_curseur(127.8, 127.77, 0.1))
  booleen("arrondi d'un demi-pas pile : pas un mouvement",
          !mouvement_curseur(128.4, 127.75, 1.3))
  booleen("un cran entier : vrai mouvement",
          mouvement_curseur(129.1, 127.8, 1.3))
  booleen("un cran vers le bas : vrai mouvement",
          mouvement_curseur(126.5, 127.8, 1.3))
  booleen("valeur absente : jamais un mouvement",
          !mouvement_curseur(NULL, 10, 1) && !mouvement_curseur(NA, 10, 1))

  cat("Couleurs\n")
  booleen("code valide conservé", identical(couleur_valide("#A1B2C3"), "#A1B2C3"))
  booleen("code court accepte",   identical(couleur_valide("#ABC"), "#ABC"))
  booleen("saisie libre rejetee", identical(couleur_valide("bleu"), "#17548C"))
  booleen("NULL rejete",          identical(couleur_valide(NULL), "#17548C"))

  cat("Affichage en graphique (simulation / evolution)\n")
  booleen("FALSE par defaut sur une mesure",
          !mesure("t3", "Test 3", 1)$graphe_simulation &&
            !mesure("t3", "Test 3", 1)$graphe_evolution)
  m2 <- mesure("t4", "Test 4", 1, graphe_simulation = TRUE, graphe_evolution = FALSE)
  booleen("simulation seule activable", m2$graphe_simulation && !m2$graphe_evolution)
  c2 <- calcul("t5", "Test 5", list(terme_indicateur("t4"), terme_constante(2)), c("mul"),
              graphe_evolution = TRUE)
  booleen("evolution activable sur un calcul, simulation reste a FALSE",
          c2$graphe_evolution && !c2$graphe_simulation)

  cat("Dependances\n")
  booleen("c est utilise par k",
          identical(dependances("c", cfg), "k"))
  booleen("k n'est utilise par personne",
          length(dependances("k", cfg)) == 0)
  booleen("aucune reference cassee",
          length(references_cassees(cfg)) == 0)
  ampute <- Filter(function(i) !identical(i$id, "i"), cfg)
  booleen("reference cassee detectee",
          identical(references_cassees(ampute), "i"))

  cat("Lecture des formules\n")
  booleen("formule courte de i",
          identical(formule_texte(cfg[[6]]), "g / h x 100"))
  booleen("formule longue de i",
          identical(formule_libelle(cfg[[6]], cfg),
                    "Taux I = Mesure G / Mesure H x 100"))

  cat("Resoudre a l'envers\n")
  booleen("division simple : b=10 retrouve depuis a=90, cible=9",
          abs(resoudre_terme(c("div"), c(90, NA), 2, 9)$valeur - 10) < 1e-9)

  # Chaine a 3 termes, comme "k = c x i / 100"
  ops3 <- c("mul", "div")
  r3 <- resoudre_terme(ops3, c(90, 85, 100), 1, 100)
  booleen("chaine a 3 termes, position 1", abs(r3$valeur - 100 * 100 / 85) < 1e-6)

  # Verification par aller-retour : resoudre puis reinjecter doit
  # redonner exactement la valeur cible de depart, quelle que soit la
  # position et l'operateur.
  verifier_aller_retour <- function(termes_val, ops, position, cible) {
    r <- resoudre_terme(ops, termes_val, position, cible)
    if (!isTRUE(r$ok)) return(FALSE)
    v <- termes_val
    v[position] <- r$valeur
    acc <- v[1]
    for (k in seq_along(ops)) acc <- operer(ops[k], acc, v[k + 1])
    is.finite(acc) && abs(acc - cible) < 1e-6
  }
  booleen("aller-retour : add, position 2 sur 2 termes",
          verifier_aller_retour(c(5, 3), c("add"), 2, 12))
  booleen("aller-retour : sub, position 1 sur 2 termes",
          verifier_aller_retour(c(5, 3), c("sub"), 1, 12))
  booleen("aller-retour : chaine a 4 termes, position 3",
          verifier_aller_retour(c(10, 4, 7, 2), c("mul", "div", "add"), 3, 50))
  booleen("aller-retour : chaine a 4 termes, position 4 (dernier)",
          verifier_aller_retour(c(10, 4, 7, 2), c("add", "sub", "mul"), 4, 50))
  booleen("aller-retour : chaine a 5 termes, position 1 (premier)",
          verifier_aller_retour(c(10, 4, 7, 2, 3), c("add", "sub", "mul", "div"), 1, 15))

  r_div0 <- resoudre_terme(c("div"), c(0, NA), 2, 5)
  booleen("division par zero rencontree -> echec explicite", !isTRUE(r_div0$ok))
  booleen("message d'echec present", nzchar(r_div0$message))

  r_pos_invalide <- resoudre_terme(c("add"), c(1, 2), 5, 10)
  booleen("position hors limites -> echec", !isTRUE(r_pos_invalide$ok))

  cat("Resoudre a l'envers, depuis un indicateur reel\n")
  ind_k <- calcul("k", "K",
                  list(terme_indicateur("c"), terme_indicateur("i"), terme_constante(100)),
                  c("mul", "div"))
  valeurs_courantes <- list(c = 90, i = 85)
  rk <- resoudre_pour_cible(ind_k, valeurs_courantes, 100, "i")
  booleen("resolution sur un vrai indicateur", isTRUE(rk$ok))
  booleen("valeur coherente ((90 x i) / 100 = 100 -> i = 10000 / 90)", abs(rk$valeur - 100 * 100 / 90) < 1e-6)

  rk2 <- resoudre_pour_cible(ind_k, valeurs_courantes, 100, "zzz")
  booleen("terme absent de la formule -> echec explicite", !isTRUE(rk2$ok))

  ind_ambigu <- calcul("m", "M",
                       list(terme_indicateur("x"), terme_indicateur("x")), c("add"))
  rk3 <- resoudre_pour_cible(ind_ambigu, list(x = 5), 20, "x")
  booleen("terme cible ambigu (present deux fois) -> echec explicite", !isTRUE(rk3$ok))

  rk4 <- resoudre_pour_cible(mesure("m2", "M2", 10), list(), 20, "x")
  booleen("resolution refusee sur une mesure (pas un calcul)", !isTRUE(rk4$ok))

  cat("Mise en forme\n")
  booleen("fmt(1234.5) = 1 234,50", identical(fmt(1234.5), "1 234,50"))
  booleen("fmt(NA) = --",           identical(fmt(NA), "--"))

  cat("\n", reussis, " / ", total, " verifications reussies\n", sep = "")
  invisible(reussis == total)
}
