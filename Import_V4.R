# =====================================================================
#  Import_SIP.R  --  alimenter les indicateurs par copier-coller
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier.
#
#  Chargement (dans cet ordre, les modules précédents sont requis) :
#      source("Moteur_SIP_V2.R")   -- fournit mesure(), calcul(),
#                                      terme_indicateur(), terme_constante(),
#                                      valider_id_indicateur()
#      source("Historique_SIP_V2.R")
#      source("Referentiel_SIP.R") -- fournit slugifier(), trouver(), position()
#      source("Annees_SIP.R")
#      source("Import_SIP.R")
#  Verification :  tester_import()
#
#  LE FORMAT, TROIS COLONNES
#      Libellé | Code | Valeur ou Calcul
#
#  Libellé    le nom de l'indicateur, sert a retrouver un indicateur
#             existant (comparaison insensible a la casse et aux
#             espaces).
#  Code       FACULTATIF. L'identifiant technique que TU choisis pour ce
#             nouvel indicateur, au lieu de laisser l'outil en deduire
#             un du libellé. Sert a ecrire des formules previsibles :
#             si tu donnes le code "a" a une ligne, une autre ligne peut
#             ecrire "a / b" en sachant exactement ce que ca designe.
#             Sans lui, l'outil propose un code déduit du libellé (comme
#             avant), ce qui reste tres bien pour de simples valeurs
#             qu'aucune formule n'a besoin de referencer.
#  Valeur ou  UNE SEULE colonne pour les deux : un nombre ("1600" ou
#  Calcul     "1 600,25") definit une MESURE ; une expression ("a / b" ou
#             "a / b x 100") definit un INDICATEUR CALCULE. L'outil
#             tranche tout seul : si le contenu se lit comme un nombre,
#             c'est une valeur, sinon on tente de le lire comme formule.
#
#  LA NOTATION D'UNE FORMULE
#  Des CODES (jamais des libellés, qui peuvent contenir des espaces) et
#  des nombres, separes par des espaces et par un des quatre operateurs
#  + - x /, evalues de GAUCHE A DROITE, sans priorité - exactement la
#  notation de la chaîne de termes du formulaire manuel. Les codes sont
#  SENSIBLES A LA CASSE, comme partout ailleurs dans l'outil : le même
#  code doit être ecrit a l'identique dans la formule qui le référence.
#
#  AUCUN eval() NI parse() : voir analyser_formule() plus bas pour le
#  detail de cette garantie.
#
#  Si un libellé correspond a un indicateur qui EXISTE DEJA, l'import ne
#  touche jamais à sa formule ni à son code : il propose seulement d'en
#  creer un nouveau sous un autre nom. Ecraser une formule existante par
#  un collage serait le genre d'erreur silencieuse qu'un audit ne
#  pardonne pas.
#
#  Un CODE explicite qui existe déjà, ou dont la forme est invalide, est
#  refuse avec la raison - jamais renomme ou suffixe en silence : c'est
#  toi qui choisis ce code pour qu'une formule ailleurs puisse s'y fier,
#  un remplacement discret casserait cette confiance.
#
#  TROIS FONCTIONS, TROIS RESPONSABILITES
#    parser_collage    : texte brut -> tableau de lignes. Mecanique.
#    apparier_import   : tableau de lignes + indicateurs existants ->
#                        un rapport ligne par ligne. Les decisions se
#                        prennent ici, y compris la validation des
#                        codes et des formules.
#    appliquer_import  : rapport -> nouvelle liste d'indicateurs.
#                        N'execute que ce que le rapport a decide.
# =====================================================================


## ------------------------------------------------------------------ ##
##  1. LECTURE D'UN NOMBRE A LA FRANCAISE                              ##
## ------------------------------------------------------------------ ##

nombre_fr <- function(x) {
  x <- as.character(x)
  if (length(x) != 1 || is.na(x)) return(NA_real_)
  x <- trimws(x)
  if (!nzchar(x)) return(NA_real_)
  x <- gsub("[\u00a0\u202f ]", "", x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}


## ------------------------------------------------------------------ ##
##  2. LECTURE DU TEXTE COLLE                                          ##
## ------------------------------------------------------------------ ##

# Decoupe un texte colle en lignes libellé / code / contenu.
#   2 champs par ligne -> (libellé, contenu), code vide : le cas le plus
#                        simple, une mise a jour de valeurs sans code a
#                        choisir.
#   3 champs ou plus   -> (libellé, code, contenu). Les champs au-dela
#                        du 3e sont ignores.
#
# Purement mecanique : ne juge pas si le contenu est un nombre ou une
# formule valide. C'est apparier_import() qui tranche.
parser_collage <- function(texte) {
  vide <- data.frame(ligne = integer(0), libelle = character(0),
                     code = character(0), contenu = character(0),
                     valeur = numeric(0), nb_colonnes = integer(0),
                     stringsAsFactors = FALSE)
  if (is.null(texte) || length(texte) != 1 || is.na(texte) ||
      !nzchar(trimws(texte))) {
    return(vide)
  }

  lignes_brutes <- strsplit(texte, "\r\n|\n|\r")[[1]]
  resultat <- list()

  for (k in seq_along(lignes_brutes)) {
    l <- lignes_brutes[k]
    if (!nzchar(trimws(l))) next   # ligne vide : ignoree en silence

    champs <- strsplit(l, "\t", fixed = TRUE)[[1]]
    lib <- if (length(champs) >= 1) trimws(champs[1]) else ""
    if (!nzchar(lib)) next

    if (length(champs) >= 3) {
      code_txt    <- trimws(champs[2])
      contenu_txt <- trimws(champs[3])
    } else {
      code_txt    <- ""
      contenu_txt <- if (length(champs) >= 2) trimws(champs[2]) else ""
    }

    resultat[[length(resultat) + 1]] <- data.frame(
      ligne = k, libelle = lib, code = code_txt, contenu = contenu_txt,
      valeur = nombre_fr(contenu_txt), nb_colonnes = length(champs),
      stringsAsFactors = FALSE)
  }

  if (length(resultat) == 0) return(vide)
  do.call(rbind, resultat)
}


## ------------------------------------------------------------------ ##
##  3. LECTURE D'UNE FORMULE (SANS eval, SANS parse)                   ##
## ------------------------------------------------------------------ ##

# GARANTIE DE SECURITE : cette fonction ne contient ni eval() ni
# parse(). Le texte est decoupe par un simple decoupage en mots
# (strsplit), chaque symbole d'operation est compare a une liste FERMEE
# de quatre possibilites via switch(), et chaque operande est soit un
# code déjà connu (comparaison exacte de chaînes), soit un nombre. Il
# n'existe aucun chemin entre le texte saisi et l'execution d'une
# fonction R arbitraire - contrairement a eval(parse(text = ...)), qui
# executerait n'importe quelle instruction R glissee dans une cellule.
analyser_formule <- function(texte, ids_disponibles) {
  tokens <- strsplit(trimws(texte), "\\s+")[[1]]
  tokens <- tokens[nzchar(tokens)]
  n <- length(tokens)

  if (n < 3 || n %% 2 == 0) {
    return(list(ok = FALSE,
               erreur = "la formule doit alterner des termes et des operateurs, par exemple : a / b"))
  }

  termes_bruts <- tokens[seq(1, n, by = 2)]
  ops_brutes   <- tokens[seq(2, n - 1, by = 2)]

  ops <- character(length(ops_brutes))
  for (k in seq_along(ops_brutes)) {
    ops[k] <- switch(ops_brutes[k],
      "+" = "add", "-" = "sub",
      "x" = , "X" = , "*" = "mul",
      "/" = "div",
      NA_character_)
    if (is.na(ops[k])) {
      return(list(ok = FALSE,
                 erreur = paste0('operateur inconnu : "', ops_brutes[k],
                                '" (utilise +, -, x ou /)')))
    }
  }

  termes <- vector("list", length(termes_bruts))
  for (k in seq_along(termes_bruts)) {
    tb <- termes_bruts[k]
    if (tb %in% ids_disponibles) {
      termes[[k]] <- terme_indicateur(tb)
    } else {
      val <- nombre_fr(tb)
      if (is.finite(val)) {
        termes[[k]] <- terme_constante(val)
      } else {
        return(list(ok = FALSE,
                   erreur = paste0('indicateur introuvable : "', tb, '" (utilise ',
                                  'un code de la colonne Code, sensible a la ',
                                  'casse, ou une valeur numerique)')))
      }
    }
  }

  list(ok = TRUE, termes = termes, operations = ops)
}


## ------------------------------------------------------------------ ##
##  4. APPARIEMENT AVEC LES INDICATEURS EXISTANTS                      ##
## ------------------------------------------------------------------ ##

trouver_par_nom <- function(indicateurs, nom) {
  cle <- tolower(trimws(nom))
  Filter(function(i) identical(tolower(trimws(i$nom)), cle), indicateurs)
}

# Suggere un indicateur EXISTANT dont le nom RESSEMBLE fortement a
# "lib", sans le matcher exactement - typiquement une faute de frappe
# ("PEC net" au lieu de "PEC nettes"). N'a de sens que si trouver_par_nom()
# n'a déjà rien trouve : sert uniquement a avertir avant de creer un
# nouvel indicateur qui pourrait être un doublon deguise par une
# coquille - jamais a fusionner ou corriger quoi que ce soit tout seul.
#
# utils::adist() (base R, aucune dependance supplementaire) calcule la
# distance d'edition de Levenshtein : le nombre minimal d'insertions,
# suppressions ou substitutions de caractères pour passer d'un mot a
# l'autre. On la rapporte a la longueur du mot le plus long, pour juger
# si l'ecart est "petit" independamment de la longueur du nom - une
# distance de 2 sur 4 caractères est enorme, sur 40 caractères est
# negligeable.
suggestion_similaire <- function(lib, indicateurs, seuil_ratio = 0.2) {
  if (length(indicateurs) == 0) return(NULL)
  noms <- vapply(indicateurs, function(i) i$nom, character(1))
  ids  <- vapply(indicateurs, function(i) i$id, character(1))

  lib_n  <- tolower(trimws(lib))
  noms_n <- tolower(trimws(noms))

  d <- as.integer(utils::adist(lib_n, noms_n))
  longueurs <- pmax(nchar(lib_n), nchar(noms_n), 1)
  ratio <- d / longueurs

  meilleur <- which.min(ratio)
  if (length(meilleur) == 0 || ratio[meilleur] == 0 || ratio[meilleur] > seuil_ratio) {
    return(NULL)
  }
  list(nom = noms[meilleur], id = ids[meilleur],
      distance = d[meilleur], ratio = ratio[meilleur])
}

# Construit le rapport ligne par ligne, en DEUX PASSES.
#
# Passe 1 : pour chaque ligne, decide sa nature (mesure ou calcul) et
# lui attribue un identifiant - celui d'un indicateur existant si son
# libellé correspond, celui que l'utilisateur a demande dans la colonne
# Code s'il est valide et libre, ou un code deduit du libellé sinon.
# Tout cela SANS regarder le contenu des formules.
#
# Passe 2 : maintenant que TOUS les identifiants du collage sont
# connus, valide chaque formule. C'est ce decoupage qui permet a une
# formule de referencer un indicateur importe plus loin dans le MEME
# collage, quel que soit l'ordre des lignes.
apparier_import <- function(lignes, indicateurs) {
  vide <- data.frame(ligne = integer(0), libelle = character(0),
                     type = character(0), valeur = numeric(0),
                     contenu = character(0), code_demande = character(0),
                     statut = character(0), id = character(0),
                     id_propose = character(0), raison = character(0),
                     stringsAsFactors = FALSE)
  attr(vide, "calculs") <- list()
  if (is.null(lignes) || nrow(lignes) == 0) return(vide)
  if (is.null(lignes$code)) lignes$code <- rep("", nrow(lignes))

  ids_existants <- if (length(indicateurs) == 0) character(0)
                   else vapply(indicateurs, function(i) i$id, character(1))

  n <- nrow(lignes)
  nature      <- rep(NA_character_, n)
  statut0     <- character(n)
  raison0     <- character(n)
  id0         <- character(n)
  id_propose0 <- character(n)
  ids_proposes_ici <- character(0)

  # Attribue un identifiant a une nouvelle ligne : le code demande s'il
  # est valide et libre, sinon un code deduit du libellé. Ne renomme et
  # ne suffixe JAMAIS un code explicitement demande : s'il est déjà
  # pris, la ligne est refusée plutôt que silencieusement modifiée -
  # une formule ailleurs pourrait compter dessus.
  attribuer_id <- function(lib, code_demande) {
    code_demande <- trimws(code_demande)
    if (nzchar(code_demande)) {
      if (!valider_id_indicateur(code_demande)) {
        return(list(ok = FALSE, id = "",
                   erreur = "code invalide : une lettre pour commencer, puis lettres, chiffres ou _"))
      }
      if (code_demande %in% ids_existants || code_demande %in% ids_proposes_ici) {
        return(list(ok = FALSE, id = "",
                   erreur = paste0('le code "', code_demande, '" est déjà utilisé')))
      }
      ids_proposes_ici <<- c(ids_proposes_ici, code_demande)
      return(list(ok = TRUE, id = code_demande, erreur = ""))
    }
    base_id <- slugifier(lib)
    if (!nzchar(base_id)) base_id <- "indicateur"
    propose <- base_id
    suf <- 1L
    while (propose %in% ids_existants || propose %in% ids_proposes_ici) {
      suf <- suf + 1L
      propose <- paste0(base_id, "-", suf)
    }
    ids_proposes_ici <<- c(ids_proposes_ici, propose)
    list(ok = TRUE, id = propose, erreur = "")
  }

  # ---- Passe 1 : nature, statut provisoire, identifiants ------------
  for (k in seq_len(n)) {
    lib     <- lignes$libelle[k]
    contenu <- lignes$contenu[k]
    a_val   <- is.finite(lignes$valeur[k])
    a_form  <- !a_val && nzchar(trimws(contenu))

    if (!a_val && !a_form) {
      statut0[k] <- "ignore"
      raison0[k] <- "ni valeur numérique ni formule dans la colonne Valeur ou Calcul"
      next
    }

    trouves <- trouver_par_nom(indicateurs, lib)
    if (length(trouves) > 1) {
      nature[k]  <- if (a_form) "calcule" else "saisie"
      statut0[k] <- "ignore"
      raison0[k] <- "libellé ambigu : plusieurs indicateurs portent ce nom"
      next
    }

    if (length(trouves) == 1) {
      # Un indicateur existant porte déjà ce libellé : on ne touche
      # jamais a sa definition, mesure ou calcul.
      ind <- trouves[[1]]
      nature[k]  <- ind$type
      statut0[k] <- if (a_val && identical(ind$type, "saisie")) "correspond" else "ignore"
      id0[k]     <- ind$id
      if (statut0[k] == "ignore") {
        raison0[k] <- if (!identical(ind$type, "saisie"))
          "indicateur calculé : sa valeur découle de sa formule"
        else
          "un indicateur porte déjà ce nom : modifier sa formule depuis l'onglet Indicateurs et calculs"
      } else if (nzchar(trimws(lignes$code[k]))) {
        raison0[k] <- "code ignoré : cet indicateur existe déjà sous son propre code"
      }
      next
    }

    # Aucune correspondance : nouvel indicateur, mesure ou calcul.
    nature[k] <- if (a_form) "calcule" else "saisie"
    att <- attribuer_id(lib, lignes$code[k])
    if (!isTRUE(att$ok)) {
      statut0[k] <- "ignore"
      raison0[k] <- att$erreur
    } else {
      statut0[k]     <- "nouveau"   # provisoire si calcul : vérifié en passe 2
      id_propose0[k] <- att$id

      # Un libellé proche d'un indicateur existant, sans le matcher
      # exactement, est souvent une faute de frappe plutot qu'un vrai
      # nouvel indicateur. On ne fusionne ni ne corrige rien tout
      # seul : on crée quand même la ligne comme demandé, mais on
      # avertit avant de valider - la même prudence que partout
      # ailleurs dans l'import.
      suggestion <- suggestion_similaire(lib, indicateurs)
      if (!is.null(suggestion)) {
        raison0[k] <- paste0('ressemble à "', suggestion$nom, '" (code existant : ',
                             suggestion$id, ') - vérifier qu\'il ne s\'agit pas ',
                             "d'une faute de frappe avant de valider.")
      }
    }
  }

  # ---- Passe 2 : validation des formules, avec tous les ids connus --
  tous_ids <- c(ids_existants, id_propose0[nzchar(id_propose0)])
  calculs  <- vector("list", n)

  for (k in seq_len(n)) {
    if (!identical(nature[k], "calcule") || !identical(statut0[k], "nouveau")) next
    ids_dispo <- setdiff(tous_ids, id_propose0[k])   # jamais soi-même
    res <- analyser_formule(lignes$contenu[k], ids_dispo)
    if (!isTRUE(res$ok)) {
      statut0[k]     <- "ignore"
      raison0[k]     <- res$erreur
      id_propose0[k] <- ""
    } else {
      calculs[[k]] <- res
    }
  }

  rap <- data.frame(
    ligne = lignes$ligne, libelle = lignes$libelle, type = nature,
    valeur = lignes$valeur, contenu = lignes$contenu,
    code_demande = lignes$code, statut = statut0,
    id = ifelse(nzchar(id0), id0, NA_character_),
    id_propose = ifelse(nzchar(id_propose0), id_propose0, NA_character_),
    raison = raison0, stringsAsFactors = FALSE)
  attr(rap, "calculs") <- calculs
  rap
}


## ------------------------------------------------------------------ ##
##  5. APPLICATION DU RAPPORT                                          ##
## ------------------------------------------------------------------ ##

appliquer_import <- function(indicateurs, appariement, creer_nouveaux = TRUE) {
  if (is.null(appariement) || nrow(appariement) == 0) {
    return(list(indicateurs = indicateurs, maj = 0L, crees = 0L,
               ignores = 0L, non_crees = 0L))
  }

  calculs <- attr(appariement, "calculs")
  if (is.null(calculs)) calculs <- vector("list", nrow(appariement))

  inds <- indicateurs
  maj <- 0L
  crees <- 0L

  for (k in seq_len(nrow(appariement))) {
    statut <- appariement$statut[k]

    if (identical(statut, "correspond")) {
      pos <- position(inds, appariement$id[k])
      if (pos > 0) {
        inds[[pos]]$valeur <- as.numeric(appariement$valeur[k])
        maj <- maj + 1L
      }

    } else if (identical(statut, "nouveau") && isTRUE(creer_nouveaux)) {
      if (identical(appariement$type[k], "calcule")) {
        def <- calculs[[k]]
        if (!is.null(def) && isTRUE(def$ok)) {
          # curseur_slider = FALSE : un indicateur importe part sans
          # curseur visible, même s'il est pilotable - a activer a la
          # main, une fois passe en revue, plutot que d'encombrer la
          # simulation de tout ce qui vient d'être colle ou charge.
          inds[[length(inds) + 1]] <- calcul(appariement$id_propose[k],
                                             appariement$libelle[k],
                                             def$termes, def$operations,
                                             curseur_slider = FALSE)
          crees <- crees + 1L
        }
      } else {
        inds[[length(inds) + 1]] <- mesure(appariement$id_propose[k],
                                           appariement$libelle[k],
                                           as.numeric(appariement$valeur[k]),
                                           curseur_actif = FALSE,
                                           curseur_slider = FALSE)
        crees <- crees + 1L
      }
    }
  }

  list(
    indicateurs = inds, maj = maj, crees = crees,
    ignores   = sum(appariement$statut == "ignore"),
    non_crees = if (isTRUE(creer_nouveaux)) 0L
                else sum(appariement$statut == "nouveau")
  )
}


## ------------------------------------------------------------------ ##
##  6. LECTURE D'UN FICHIER .ODS                                       ##
## ------------------------------------------------------------------ ##
#
#  FORMAT ATTENDU : une feuille avec en-tete, colonnes "Libellé", "Code"
#  (facultative) et "Valeur" (accepte aussi "Calcul", "Valeur ou
#  calcul", "Montant"...) - accents et casse sans importance, ordre
#  libre : la recherche se fait par nom d'en-tete, jamais par position.

.normaliser_entete <- function(x) {
  x <- tolower(trimws(as.character(x)))
  iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
}

feuilles_ods <- function(chemin) {
  if (!requireNamespace("readODS", quietly = TRUE)) {
    stop('Paquet manquant. install.packages("readODS")', call. = FALSE)
  }
  if (!file.exists(chemin)) stop("Fichier introuvable.", call. = FALSE)
  readODS::list_ods_sheets(chemin)
}

# Lit une feuille et renvoie un tableau au MEME FORMAT que
# parser_collage() : ligne / libellé / code / contenu / valeur /
# nb_colonnes. Les deux sources alimentent ensuite le même
# apparier_import(), sans aucune logique dupliquee.
lire_fichier_ods <- function(chemin, feuille = 1) {
  vide <- data.frame(ligne = integer(0), libelle = character(0),
                     code = character(0), contenu = character(0),
                     valeur = numeric(0), nb_colonnes = integer(0),
                     stringsAsFactors = FALSE)
  if (!requireNamespace("readODS", quietly = TRUE)) {
    stop('Paquet manquant. install.packages("readODS")', call. = FALSE)
  }
  if (!file.exists(chemin)) stop("Fichier introuvable.", call. = FALSE)

  d <- try(readODS::read_ods(chemin, sheet = feuille, col_names = TRUE),
           silent = TRUE)
  if (inherits(d, "try-error") || !is.data.frame(d) || ncol(d) < 2 ||
      nrow(d) == 0) {
    stop("Feuille illisible, vide, ou avec moins de deux colonnes.",
         call. = FALSE)
  }

  entetes <- .normaliser_entete(names(d))
  col_lib <- which(entetes %in% c("libelle", "nom", "indicateur"))
  col_code <- which(entetes %in% c("code", "id", "identifiant"))
  col_val <- which(entetes %in% c("valeur", "valeur de base", "valeur ou calcul",
                                  "montant", "calcul"))
  if (length(col_lib) == 0 || length(col_val) == 0) {
    stop(paste0('Colonnes introuvables. Le fichier doit contenir une ',
               'colonne "Libelle" et une colonne "Valeur" (accents et ',
               'casse sans importance).'), call. = FALSE)
  }
  col_lib  <- col_lib[1]
  col_val  <- col_val[1]
  col_code <- if (length(col_code) > 0) col_code[1] else NA_integer_

  lib_brut <- as.character(d[[col_lib]])
  val_txt  <- as.character(d[[col_val]])
  val_txt  <- ifelse(is.na(val_txt), "", trimws(val_txt))
  code_txt <- if (!is.na(col_code)) {
    ct <- as.character(d[[col_code]])
    ifelse(is.na(ct), "", trimws(ct))
  } else {
    rep("", nrow(d))
  }

  resultat <- list()
  for (k in seq_len(nrow(d))) {
    lib <- trimws(lib_brut[k])
    if (is.na(lib) || !nzchar(lib)) next
    resultat[[length(resultat) + 1]] <- data.frame(
      ligne = k, libelle = lib, code = code_txt[k], contenu = val_txt[k],
      valeur = nombre_fr(val_txt[k]),
      nb_colonnes = 2L + as.integer(!is.na(col_code)),
      stringsAsFactors = FALSE)
  }
  if (length(resultat) == 0) return(vide)
  do.call(rbind, resultat)
}


## ------------------------------------------------------------------ ##
##  7. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

tester_import <- function() {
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

  cat("Lecture d'un nombre a la francaise\n")
  v("virgule decimale", identical(nombre_fr("4500,25"), 4500.25))
  v("espace insecable", identical(nombre_fr("4\u00a0500,25"), 4500.25))
  v("texte -> NA",      is.na(nombre_fr("abc")))

  cat("Decoupage du texte colle (2 et 3 colonnes)\n")
  l <- parser_collage("PEC nettes\t1600\nEffectif\t12")
  v("2 colonnes : code vide", all(l$code == ""))
  v("2 colonnes : contenu et valeur corrects",
    identical(l$contenu, c("1600", "12")) && identical(l$valeur, c(1600, 12)))

  l2 <- parser_collage("PEC nettes\ta\t1600\nEffectif\tb\t12")
  v("3 colonnes : code lu", identical(l2$code, c("a", "b")))
  v("3 colonnes : contenu apres le code", identical(l2$valeur, c(1600, 12)))

  l3 <- parser_collage("Productivite\tprod2\ta / b")
  v("formule dans la 3e colonne", identical(l3$contenu[1], "a / b"))
  v("valeur NA quand le contenu est une formule", is.na(l3$valeur[1]))

  cat("Analyse d'une formule (sans eval, sans parse)\n")
  r1 <- analyser_formule("a / b", c("a", "b"))
  v("formule simple valide", isTRUE(r1$ok))
  v("operande code, pas libellé",
    identical(r1$termes[[1]]$genre, "indicateur") && identical(r1$termes[[1]]$id, "a"))
  v("nombre pair de termes refuse", !isTRUE(analyser_formule("a /", c("a"))$ok))
  v("operateur inconnu refuse", !isTRUE(analyser_formule("a ^ b", c("a","b"))$ok))
  v("operande inconnu refuse", !isTRUE(analyser_formule("a / zzz", c("a"))$ok))
  v("sensible a la casse : A != a", !isTRUE(analyser_formule("A / b", c("a","b"))$ok))

  cat("Appariement de base (mesures)\n")
  cfg <- list(
    mesure("pec", "PEC nettes", 1000),
    mesure("etp", "Effectif", 10),
    mesure("dup1", "Doublon", 1),
    mesure("dup2", "Doublon", 2),
    calcul("prod", "Productivite",
           list(terme_indicateur("pec"), terme_indicateur("etp")), c("div"))
  )

  a <- apparier_import(parser_collage("PEC nettes\t1600"), cfg)
  v("correspondance trouvee", identical(a$statut[1], "correspond"))
  v("type mesure", identical(a$type[1], "saisie"))

  a2 <- apparier_import(parser_collage("Productivite\t150"), cfg)
  v("indicateur calcule ignore (valeur)", identical(a2$statut[1], "ignore"))

  a3 <- apparier_import(parser_collage("Doublon\t5"), cfg)
  v("libellé ambigu ignore", identical(a3$statut[1], "ignore"))
  v("raison mentionne l'ambiguite", grepl("ambigu", a3$raison[1]))

  a4 <- apparier_import(parser_collage("Reclamations\t40"), cfg)
  v("libellé inconnu -> nouveau", identical(a4$statut[1], "nouveau"))
  v("id proposé déduit du libellé", valider_id_indicateur(a4$id_propose[1]))

  a5 <- apparier_import(parser_collage("Vide\t"), cfg)
  v("ni valeur ni formule -> ignore", identical(a5$statut[1], "ignore"))
  v("raison explicite", grepl("ni valeur", a5$raison[1]))

  cat("Le code explicite\n")
  c1 <- apparier_import(parser_collage("Reclamations\trecl\t40"), cfg)
  v("code explicite repris tel quel", identical(c1$id_propose[1], "recl"))

  c2 <- apparier_import(parser_collage("Reclamations\tpec\t40"), cfg)
  v("code déjà existant refuse", identical(c2$statut[1], "ignore"))
  v("raison mentionne le code déjà utilise", grepl("déjà utilisé", c2$raison[1]))

  c3 <- apparier_import(parser_collage("A\tabc def\t1"), cfg)
  v("code de forme invalide refuse", identical(c3$statut[1], "ignore"))
  v("raison mentionne la forme du code", grepl("code invalide", c3$raison[1]))

  c4 <- apparier_import(parser_collage("R1\tdup\t1\nR2\tdup\t2"), cfg)
  v("deux lignes mêmes code explicite : la 2e refusee",
    identical(c4$statut[1], "nouveau") && identical(c4$statut[2], "ignore"))
  v("code non renomme en silence (refus, pas suffixe)",
    identical(c4$id_propose[1], "dup") && is.na(c4$id_propose[2]))

  c5 <- apparier_import(parser_collage("PEC nettes\tnouveaucode\t1600"), cfg)
  v("code fourni sur une ligne qui correspond déjà : ignore mais signale",
    identical(c5$statut[1], "correspond") && grepl("code ignoré", c5$raison[1]))

  cat("Import d'indicateurs calcules, avec codes explicites\n")
  b1 <- apparier_import(parser_collage("Productivite2\tp2\tpec / etp"), cfg)
  v("nouveau calcul via code explicite", identical(b1$statut[1], "nouveau"))
  v("id = code demande", identical(b1$id_propose[1], "p2"))
  r_b1 <- appliquer_import(cfg, b1, creer_nouveaux = TRUE)
  vv1 <- calculer_tout(r_b1$indicateurs, valeurs_de_base(r_b1$indicateurs))
  v("valeur calculee correcte (1000/10 = 100)", abs(vv1[["p2"]] - 100) < 1e-9)

  b2 <- apparier_import(parser_collage("Taux\ttx\tpec / etp x 100"), cfg)
  r_b2 <- appliquer_import(cfg, b2, creer_nouveaux = TRUE)
  vv2 <- calculer_tout(r_b2$indicateurs, valeurs_de_base(r_b2$indicateurs))
  v("chaîne a 3 termes (1000/10 x 100 = 10000)", abs(vv2[["tx"]] - 10000) < 1e-9)

  b3 <- apparier_import(parser_collage("PEC nettes\t\tpec / etp"), cfg)
  v("nom déjà utilise -> ignore (pas d'ecrasement de formule)",
    identical(b3$statut[1], "ignore"))

  b4 <- apparier_import(parser_collage("Auto\tauto\tauto / 2"), cfg)
  v("auto-référence refusee", identical(b4$statut[1], "ignore"))

  cat("Codes choisis a l'avance, chaine de nouveaux indicateurs\n")
  texte_chaine <- paste("Ecart\tec\ta - b", "Stock A\ta\t500", "Stock B\tb\t300",
                        sep = "\n")
  bc <- apparier_import(parser_collage(texte_chaine), cfg)
  v("le calcul référence des codes pas encore créés : accepté quand même",
    identical(bc$statut[bc$libelle == "Ecart"], "nouveau"))
  r_bc <- appliquer_import(cfg, bc, creer_nouveaux = TRUE)
  v("3 créations", r_bc$crees == 3)
  vv <- calculer_tout(r_bc$indicateurs, valeurs_de_base(r_bc$indicateurs))
  v("resultat correct malgre l'ordre inverse (500-300=200)",
    abs(vv[["ec"]] - 200) < 1e-9)

  cat("Correspondance approximative (suggestion de faute de frappe)\n")
  cfg_sugg <- list(mesure("pec", "PEC nettes", 1000),
                   mesure("tq", "Taux qualite", 90))

  s1 <- suggestion_similaire("Taux qualitee", cfg_sugg)
  v("typo evidente detectee", !is.null(s1) && identical(s1$nom, "Taux qualite"))
  v("distance d'edition correcte (1 caractère)", s1$distance == 1)

  s2 <- suggestion_similaire("PEC net", cfg_sugg)
  v("un raccourci trop different n'est pas assimile a une typo (au-dela du seuil)",
    is.null(s2))

  s3 <- suggestion_similaire("Reclamations", cfg_sugg)
  v("aucun nom proche -> aucune suggestion", is.null(s3))

  s4 <- suggestion_similaire("PEC nettes", cfg_sugg)
  v("correspondance exacte -> pas de suggestion (rien a signaler)", is.null(s4))

  v("liste d'indicateurs vide -> aucune suggestion",
    is.null(suggestion_similaire("Taux qualite", list())))

  cat("La suggestion apparait dans le rapport d'import, sans bloquer la creation\n")
  a_typo <- apparier_import(parser_collage("Taux qualitee\t95"), cfg_sugg)
  v("la ligne reste 'nouveau' malgre la ressemblance",
    identical(a_typo$statut[1], "nouveau"))
  v("la raison mentionne la ressemblance", grepl("ressemble", a_typo$raison[1]))
  v("le code existant est cite dans l'avertissement", grepl("tq", a_typo$raison[1]))

  a_sans_typo <- apparier_import(parser_collage("Reclamations\t40"), cfg_sugg)
  v("aucun avertissement quand rien ne ressemble", !nzchar(a_sans_typo$raison[1]))

  cat("Application du rapport et bascule creer_nouveaux\n")
  lignes <- parser_collage(paste("PEC nettes\t1650", "Nouveau\tn1\t99", sep = "\n"))
  app <- apparier_import(lignes, cfg)
  r1 <- appliquer_import(cfg, app, creer_nouveaux = TRUE)
  v("1 mise à jour, 1 création", r1$maj == 1 && r1$crees == 1)
  nouveau_ind <- Find(function(i) identical(i$id, "n1"), r1$indicateurs)
  v("un indicateur importe part sans curseur actif",
    !is.null(nouveau_ind) && isFALSE(nouveau_ind$curseur_actif))
  v("un indicateur importe part sans glissiere",
    !is.null(nouveau_ind) && isFALSE(nouveau_ind$curseur_slider))
  r2 <- appliquer_import(cfg, app, creer_nouveaux = FALSE)
  v("aucune création si désactivée, mais la maj a lieu",
    r2$crees == 0 && r2$non_crees == 1 && r2$maj == 1)

  r3 <- appliquer_import(cfg, apparier_import(parser_collage(""), cfg))
  v("collage vide : rien ne change", length(r3$indicateurs) == 5 && r3$maj == 0)

  cat("Lecture d'un fichier .ods\n")
  if (requireNamespace("readODS", quietly = TRUE)) {
    tmp_ods <- tempfile(fileext = ".ods")

    df1 <- data.frame(Libelle = c("PEC nettes", "Effectif"),
                      Valeur = c("4 500,25", "12"), stringsAsFactors = FALSE)
    df2 <- data.frame(Libelle = c("Stock C", "Ecart2"),
                      Code = c("sc", "ec2"),
                      Calcul = c("700", "sc - etp"),
                      stringsAsFactors = FALSE)

    readODS::write_ods(df1, tmp_ods, sheet = "Feuille1")
    readODS::write_ods(df2, tmp_ods, sheet = "Feuille2", append = TRUE)

    l_ods <- lire_fichier_ods(tmp_ods, feuille = "Feuille1")
    v("2 lignes lues, sans colonne Code", nrow(l_ods) == 2 && all(l_ods$code == ""))
    v("valeur avec virgule lue", identical(l_ods$valeur[1], 4500.25))

    l_ods2 <- lire_fichier_ods(tmp_ods, feuille = "Feuille2")
    v("colonne Code lue depuis le fichier", identical(l_ods2$code, c("sc", "ec2")))
    v("en-tete Calcul reconnu comme colonne de contenu",
      identical(l_ods2$contenu[2], "sc - etp"))

    app_ods <- apparier_import(l_ods2, cfg)
    res_ods <- appliquer_import(cfg, app_ods, creer_nouveaux = TRUE)
    v("mesure et calcul importés ensemble depuis un fichier", res_ods$crees == 2)
    sc_ind  <- Find(function(i) identical(i$id, "sc"), res_ods$indicateurs)
    ec2_ind <- Find(function(i) identical(i$id, "ec2"), res_ods$indicateurs)
    v("la mesure importee depuis un .ods part sans curseur",
      !is.null(sc_ind) && isFALSE(sc_ind$curseur_actif) && isFALSE(sc_ind$curseur_slider))
    v("le calcul importe depuis un .ods part sans glissiere",
      !is.null(ec2_ind) && isFALSE(ec2_ind$curseur_slider))
    vv3 <- calculer_tout(res_ods$indicateurs, valeurs_de_base(res_ods$indicateurs))
    v("le calcul du fichier référence la mesure du même fichier (700-10=690)",
      abs(vv3[["ec2"]] - 690) < 1e-9)

    refuse("fichier inexistant", lire_fichier_ods("nexiste-pas.ods"))

    unlink(tmp_ods)
  } else {
    cat("  (readODS non installe : tests ODS sautes - install.packages(\"readODS\"))\n")
  }

  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
