# =============================================================================
#  Dépendances des indicateurs — analyse des formules d'un fichier Calc (.ods)
# -----------------------------------------------------------------------------
#  1. On importe le fichier .ods
#  2. On choisit l'indicateur objectif
#  3. L'outil remonte toutes les formules et affiche le déroulé des calculs
#  Chaque indicateur reçoit un code automatique : a, b, ..., z, aa, ab, ...
#  4. Onglet « Export vers SIP » : fichier prêt pour l'import de l'outil SIP
#
#  Paquets nécessaires : install.packages(c("shiny", "bslib", "xml2", "readODS"))
#  Lancement : ouvrir ce fichier dans RStudio puis cliquer sur "Run App"
# =============================================================================

library(shiny)
library(bslib)
library(xml2)

options(shiny.maxRequestSize = 50 * 1024^2)   # fichiers jusqu'à 50 Mo


# =============================================================================
# PARTIE 1 — Codes et lettres de colonnes
# =============================================================================

# Numéro -> code : 1 = "a", 26 = "z", 27 = "aa", 28 = "ab", 703 = "aaa"
# C'est une base 26 "sans zéro" (le même système que les colonnes de Calc).
code_depuis_numero <- function(n) {
  vapply(n, function(k) {
    s <- ""
    while (k > 0) {
      reste <- (k - 1) %% 26
      s <- paste0(letters[reste + 1], s)
      k <- (k - 1) %/% 26
    }
    s
  }, character(1), USE.NAMES = FALSE)
}

# Même logique pour les lettres de colonnes Calc : 1 = "A", 27 = "AA"
num_vers_col <- function(n) toupper(code_depuis_numero(n))

# Sens inverse : "A" = 1, "AA" = 27
col_vers_num <- function(lettres) {
  vapply(lettres, function(l) {
    chiffres <- utf8ToInt(toupper(l)) - 64L          # A=1, B=2, ...
    sum(chiffres * 26^(rev(seq_along(chiffres)) - 1))
  }, numeric(1), USE.NAMES = FALSE)
}

# Identifiant unique d'une cellule : "Feuille|ligne|colonne"
cle <- function(feuille, ligne, col) paste(feuille, ligne, col, sep = "|")


# =============================================================================
# PARTIE 2 — Lecture du fichier .ods
# -----------------------------------------------------------------------------
# Un .ods est un zip. Le fichier "content.xml" qu'il contient décrit chaque
# cellule, avec sa formule (attribut table:formula) et sa valeur affichée.
# =============================================================================

lire_feuille <- function(feuille, ns) {
  nom    <- xml_attr(feuille, "table:name", ns)
  lignes <- xml_find_all(feuille, ".//table:table-row", ns)
  morceaux  <- vector("list", length(lignes))
  num_ligne <- 1L
  
  for (k in seq_along(lignes)) {
    lg <- lignes[[k]]
    
    # Piège : Calc compresse les lignes identiques (souvent des milliers de
    # lignes vides en fin de feuille) avec "number-rows-repeated"
    rep_l <- as.integer(xml_attr(lg, "table:number-rows-repeated", ns))
    if (is.na(rep_l)) rep_l <- 1L
    
    cel <- xml_find_all(lg, "./table:table-cell | ./table:covered-table-cell", ns)
    
    if (length(cel) > 0) {
      # Même piège pour les colonnes : "number-columns-repeated"
      rep_c <- as.integer(xml_attr(cel, "table:number-columns-repeated", ns))
      rep_c[is.na(rep_c)] <- 1L
      
      formule <- xml_attr(cel, "table:formula", ns)
      valeur  <- xml_attr(cel, "office:value", ns)       # valeur numérique brute
      texte   <- trimws(xml_text(cel))                   # valeur telle qu'affichée
      debut   <- cumsum(c(1L, head(rep_c, -1)))     # colonne de départ de chaque nœud
      pleine  <- !is.na(formule) | nzchar(texte)
      
      if (any(pleine)) {
        idx  <- which(pleine)
        n_c  <- pmin(rep_c[idx], 1024L)
        cols <- unlist(Map(function(d, n) d + seq_len(n) - 1L, debut[idx], n_c))
        src  <- rep(idx, n_c)
        n_l  <- min(rep_l, 1024L)
        
        morceaux[[k]] <- data.frame(
          feuille = nom,
          ligne   = rep(num_ligne + seq_len(n_l) - 1L, each = length(cols)),
          col     = rep(cols, n_l),
          formule = rep(formule[src], n_l),
          valeur  = rep(valeur[src], n_l),
          texte   = rep(texte[src], n_l),
          stringsAsFactors = FALSE
        )
      }
    }
    num_ligne <- num_ligne + rep_l
  }
  do.call(rbind, morceaux)
}

lire_ods <- function(chemin) {
  dossier <- tempfile()
  dir.create(dossier)
  unzip(chemin, files = "content.xml", exdir = dossier)
  doc <- read_xml(file.path(dossier, "content.xml"))
  ns  <- xml_ns(doc)
  
  # On retire les commentaires de cellules pour ne garder que les valeurs
  xml_remove(xml_find_all(doc, "//office:annotation", ns))
  
  feuilles <- xml_find_all(doc, "//office:spreadsheet/table:table", ns)
  cl <- do.call(rbind, lapply(feuilles, lire_feuille, ns = ns))
  if (is.null(cl) || nrow(cl) == 0) stop("aucune cellule remplie dans ce fichier.")
  
  cl$cle <- cle(cl$feuille, cl$ligne, cl$col)
  cl
}


# =============================================================================
# PARTIE 3 — Analyse des références dans les formules
# -----------------------------------------------------------------------------
# Dans le XML, les formules ressemblent à :  of:=[.C2]/[.E2]*100
#   [.C2]                 -> cellule C2 de la même feuille
#   [.$B$2]               -> référence absolue
#   [$Parametres.B1]      -> autre feuille
#   [.B2:.F2]             -> plage
# =============================================================================

motif_ref    <- "\\[[^]]+\\]"
motif_partie <- "^(?:'((?:[^']|'')*)'|([^.']*))?\\.\\$?([A-Z]*)\\$?([0-9]*)$"

# Nombre écrit dans une formule. Le « regard en arrière » (?<!...) refuse un
# chiffre collé à une lettre, un point ou un $ : ainsi le 2 de C2, le 10 de
# LOG10 ou le 1 de $B$1 ne sont pas pris pour des constantes.
motif_nombre  <- "(?<![A-Za-z_.0-9$])[0-9]+(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?"
motif_element <- paste0(motif_ref, "|", motif_nombre)     # une référence OU un nombre

format_nombre <- function(v) {
  vapply(v, function(x) format(x, scientific = FALSE, digits = 15, trim = TRUE), character(1))
}

# Toutes les constantes du fichier : une par valeur distincte, codées à la
# suite des indicateurs (si 14 indicateurs a…n, les constantes partent de o)
constantes_du_fichier <- function(cl, depart) {
  f <- cl$formule[!is.na(cl$formule)]
  f <- gsub(motif_ref, " ", f)                 # on masque les références…
  f <- gsub("\"[^\"]*\"", " ", f)             # …et les textes entre guillemets
  vals <- unique(as.numeric(unlist(regmatches(f, gregexpr(motif_nombre, f, perl = TRUE)))))
  data.frame(v = vals, texte = format_nombre(vals),
             code = code_depuis_numero(depart + seq_along(vals)), stringsAsFactors = FALSE)
}

code_constante <- function(v, cx) {
  i <- match(v, cx$const$v)
  if (is.na(i)) NA_character_ else cx$const$code[i]
}

# Décode un morceau du type ".C2" ou "$Parametres.$B$1"
decoder_partie <- function(p, feuille_defaut) {
  p <- sub("^\\$", "", p)
  m <- regmatches(p, regexec(motif_partie, p, perl = TRUE))[[1]]
  if (length(m) == 0) return(NULL)
  f <- if (nzchar(m[2])) gsub("''", "'", m[2]) else if (nzchar(m[3])) m[3] else feuille_defaut
  list(f = f,
       c = if (nzchar(m[4])) col_vers_num(m[4]) else NA,
       r = if (nzchar(m[5])) as.integer(m[5]) else NA)
}

# Décode une référence complète "[...]" (cellule ou plage)
decoder_ref <- function(txt, feuille_ctx) {
  x <- gsub("^\\[|\\]$", "", txt)
  if (grepl("#", x, fixed = TRUE)) return(NULL)       # #REF! ou fichier externe
  parts <- strsplit(x, ":", fixed = TRUE)[[1]]
  a <- decoder_partie(parts[1], feuille_ctx)
  if (is.null(a)) return(NULL)
  b <- if (length(parts) > 1) decoder_partie(parts[2], a$f) else a
  if (is.null(b)) return(NULL)
  list(f = a$f, c1 = a$c, r1 = a$r, c2 = b$c, r2 = b$r, texte = x)
}

# Nom lisible d'une cellule : code d'indicateur si possible, sinon "Feuille.B3"
etiquette <- function(f, r, c, cx) {
  i <- match(c, cx$ind$col)
  if (f == cx$feuille && !is.na(i)) {
    if (r == cx$ligne) return(list(court = cx$ind$code[i], long = cx$ind$nom[i]))
    return(list(court = paste0(cx$ind$code[i], "[L", r, "]"),
                long  = paste0(cx$ind$nom[i], " (ligne ", r, ")")))
  }
  court <- paste0(if (f != cx$feuille) paste0(f, ".") else "", num_vers_col(c), r)
  long  <- court
  # Si la cellule de gauche contient un libellé texte, on s'en sert
  g <- unname(cx$index[cle(f, r, c - 1)])
  if (c > 1 && !is.na(g) && is.na(cx$cl$formule[g]) && nzchar(cx$cl$texte[g]) &&
      is.na(suppressWarnings(as.numeric(sub(",", ".", cx$cl$texte[g], fixed = TRUE))))) {
    long <- paste0(cx$cl$texte[g], " (", court, ")")
  }
  list(court = court, long = long)
}

# Remplace une référence "[...]" par son code (mode "court") ou son nom ("long")
libelle_ref <- function(txt, feuille_ctx, cx, mode) {
  ref <- decoder_ref(txt, feuille_ctx)
  if (is.null(ref)) return(txt)
  if (anyNA(c(ref$c1, ref$c2, ref$r1, ref$r2))) {      # colonne ou ligne entière
    lab <- gsub("(^|:)\\.", "\\1", gsub("$", "", ref$texte, fixed = TRUE))
  } else {
    lab <- etiquette(ref$f, ref$r1, ref$c1, cx)[[mode]]
    if (ref$c1 != ref$c2 || ref$r1 != ref$r2) {
      lab <- paste0(lab, ":", etiquette(ref$f, ref$r2, ref$c2, cx)[[mode]])
    }
  }
  if (mode == "long") paste0("[", lab, "]") else lab
}

# Traduit une formule complète, ex. "of:=[.C2]/[.E2]*100"
#   mode "court" -> "c/e*o"             (o = code de la constante 100)
#   mode "long"  -> "[Traités]/[Heures]*100"
traduire <- function(formule, feuille_ctx, cx, mode = "court") {
  if (is.na(formule)) return(NA_character_)
  f <- sub("^[a-z]+:=", "", formule)
  f <- sub("^=", "", f)
  pos      <- gregexpr(motif_element, f, perl = TRUE)
  elements <- regmatches(f, pos)[[1]]
  if (length(elements) > 0) {
    regmatches(f, pos) <- list(vapply(elements, function(el) {
      if (startsWith(el, "[")) return(libelle_ref(el, feuille_ctx, cx, mode))
      code <- code_constante(as.numeric(el), cx)
      if (mode == "court" && !is.na(code)) code else el
    }, character(1), USE.NAMES = FALSE))
  }
  gsub(";", "; ", f, fixed = TRUE)
}


# =============================================================================
# PARTIE 4 — Remontée des dépendances (parcours récursif)
# =============================================================================

noeud_cellule <- function(f, r, c) list(type = "cellule", f = f, r = r, c = c, cle = cle(f, r, c))

# Liste des cellules et constantes utilisées par la formule d'un nœud
dependances <- function(nd, cx) {
  if (nd$type != "cellule") return(list())
  i <- unname(cx$index[nd$cle])
  if (is.na(i) || is.na(cx$cl$formule[i])) return(list())
  
  elements <- regmatches(cx$cl$formule[i], gregexpr(motif_element, cx$cl$formule[i], perl = TRUE))[[1]]
  sortie <- list()
  for (txt in elements) {
    if (!startsWith(txt, "[")) {                          # nombre écrit dans la formule
      v <- as.numeric(txt)
      if (!is.na(code_constante(v, cx))) {
        sortie[[length(sortie) + 1]] <- list(type = "constante", v = v, cle = paste0("const|", v))
      }
      next
    }
    ref <- decoder_ref(txt, nd$f)
    if (is.null(ref)) next
    n <- if (anyNA(c(ref$c1, ref$c2, ref$r1, ref$r2))) Inf else
      (abs(ref$c2 - ref$c1) + 1) * (abs(ref$r2 - ref$r1) + 1)
    
    if (n == 1) {
      sortie[[length(sortie) + 1]] <- noeud_cellule(ref$f, ref$r1, ref$c1)
    } else if (n <= 50) {                                 # petite plage : on détaille
      for (r in ref$r1:ref$r2) for (c in ref$c1:ref$c2) {
        k <- cle(ref$f, r, c)
        if (!is.na(cx$index[k])) sortie[[length(sortie) + 1]] <- noeud_cellule(ref$f, r, c)
      }
    } else {                                              # grande plage : un seul bloc
      sortie[[length(sortie) + 1]] <- list(type = "plage", cle = paste0("plage|", ref$texte),
                                           lab = libelle_ref(txt, nd$f, cx, "court"))
    }
  }
  sortie[!duplicated(vapply(sortie, `[[`, "", "cle"))]
}

# Informations affichables d'un nœud
decrire <- function(nd, cx) {
  if (nd$type == "constante") {
    i <- match(nd$v, cx$const$v)
    return(list(nd = nd, court = cx$const$code[i], long = paste("Constante", cx$const$texte[i]),
                valeur = cx$const$texte[i], a_formule = FALSE, f_court = NA, f_long = NA))
  }
  if (nd$type == "plage") {
    return(list(nd = nd, court = nd$lab, long = paste("Plage", nd$lab), valeur = "(plage de cellules)",
                a_formule = FALSE, f_court = NA, f_long = NA))
  }
  e <- etiquette(nd$f, nd$r, nd$c, cx)
  i <- unname(cx$index[nd$cle])
  formule <- if (is.na(i)) NA else cx$cl$formule[i]
  list(nd = nd, court = e$court, long = e$long,
       valeur    = if (is.na(i)) "(vide)" else cx$cl$texte[i],
       a_formule = !is.na(formule),
       f_court   = traduire(formule, nd$f, cx, "court"),
       f_long    = traduire(formule, nd$f, cx, "long"))
}

explorer <- function(depart, cx) {
  etat <- new.env()
  etat$arbre <- character(0); etat$faits <- character(0)
  etat$etapes <- list(); etat$entrees <- list(); etat$constantes <- list()
  
  visiter <- function(nd, prefixe, dernier, chemin, racine = FALSE) {
    d <- decrire(nd, cx)
    branche <- if (racine) "" else if (dernier) "└─ " else "├─ "
    txt <- paste0(prefixe, branche, d$court, if (d$long != d$court) paste0("  ", d$long))
    if (d$a_formule) txt <- paste0(txt, "  =  ", d$f_court)
    txt <- paste0(txt, "   ⇒ ", d$valeur)
    
    if (nd$cle %in% chemin) {                             # A dépend de B qui dépend de A
      etat$arbre <- c(etat$arbre, paste0(txt, "   (référence circulaire)"))
      return(invisible())
    }
    if (d$a_formule && nd$cle %in% etat$faits) {          # déjà détaillé ailleurs
      etat$arbre <- c(etat$arbre, paste0(txt, "   (détaillé plus haut)"))
      return(invisible())
    }
    etat$arbre <- c(etat$arbre, txt)
    
    enfants <- dependances(nd, cx)
    prefixe_enfant <- paste0(prefixe, if (racine) "" else if (dernier) "   " else "│  ")
    for (k in seq_along(enfants)) {
      visiter(enfants[[k]], prefixe_enfant, k == length(enfants), c(chemin, nd$cle))
    }
    
    # Ordre "post-fixe" : un calcul n'est noté qu'après tous ses ingrédients,
    # ce qui donne naturellement l'ordre dans lequel il faut calculer
    if (!(nd$cle %in% etat$faits)) {
      etat$faits <- c(etat$faits, nd$cle)
      if (d$a_formule)                  etat$etapes[[length(etat$etapes) + 1]] <- d
      else if (nd$type == "constante")  etat$constantes[[length(etat$constantes) + 1]] <- d
      else                              etat$entrees[[length(etat$entrees) + 1]] <- d
    }
  }
  
  visiter(depart, "", TRUE, character(0), racine = TRUE)
  
  etapes <- do.call(rbind, lapply(seq_along(etat$etapes), function(k) {
    d <- etat$etapes[[k]]
    data.frame(`Étape` = k, `Réf.` = d$court, `Libellé` = d$long,
               `Calcul (codes)` = paste(d$court, "=", d$f_court),
               `Calcul (noms)`  = d$f_long, `Résultat` = d$valeur,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  entrees <- do.call(rbind, lapply(etat$entrees, function(d) {
    data.frame(`Réf.` = d$court, `Libellé` = d$long, `Valeur` = d$valeur,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  constantes <- do.call(rbind, lapply(etat$constantes, function(d) {
    data.frame(`Réf.` = d$court, `Libellé` = d$long, `Valeur` = d$valeur,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  list(arbre = etat$arbre, etapes = etapes, entrees = entrees, constantes = constantes,
       details_etapes = etat$etapes, details_entrees = etat$entrees,
       details_constantes = etat$constantes)
}


# =============================================================================
# PARTIE 5 — Conversion vers le format d'import SIP
# -----------------------------------------------------------------------------
# Format cible : Libellé | Code | Valeur ou Calcul
# Le moteur SIP calcule de GAUCHE À DROITE, sans priorité ni parenthèses.
# Calc, lui, respecte les priorités. Il faut donc réécrire chaque formule.
#
# Principe : « G op D » donne le bon résultat de gauche à droite si D est un
# élément simple (un code ou un nombre). Si D est une expression composée,
# on la sort dans un indicateur intermédiaire, qui devient un simple code.
#
#   Calc :  i = g * p + h * q        SIP :  j = h x q        (intermédiaire)
#                                           i = g x p + j
# =============================================================================

# ---- 5.1 Découper une formule en jetons ------------------------------------
# "of:=[.C2]/([.E2]+1)"  ->  [.C2]  /  (  [.E2]  +  1  )
decouper_formule <- function(f) {
  f <- sub("^[a-z]+:=", "", f)
  f <- sub("^=", "", f)
  motifs <- c(ref    = "^\\[[^]]+\\]",
              num    = "^[0-9]+(\\.[0-9]+)?([eE][-+]?[0-9]+)?",
              fonc   = "^[A-Za-z_][A-Za-z0-9_.]*(?=\\s*\\()",
              op     = "^(<>|<=|>=|[-+*/^&=<>%])",
              par    = "^[();]",
              texte  = "^\"[^\"]*\"",
              espace = "^\\s+")
  jetons <- list()
  while (nzchar(f)) {
    trouve <- FALSE
    for (type in names(motifs)) {
      m <- regmatches(f, regexpr(motifs[[type]], f, perl = TRUE))
      if (length(m) == 1 && nzchar(m)) {
        if (type != "espace") jetons[[length(jetons) + 1]] <- list(type = type, val = m)
        f <- substring(f, nchar(m) + 1)
        trouve <- TRUE
        break
      }
    }
    if (!trouve) stop("élément non reconnu « ", substr(f, 1, 15), " »")
  }
  jetons
}

# ---- 5.2 Construire l'arbre de la formule (respecte les priorités Calc) ----
# Chaque niveau de fonction = un niveau de priorité :
#   expr  : + et -      (le plus faible)
#   terme : * et /
#   unaire: signe -, pourcentage
#   primaire : nombre, référence, (parenthèses), SOMME(...)
analyser_formule <- function(formule) {
  jetons <- decouper_formule(formule)
  pos <- 1
  voir     <- function() if (pos <= length(jetons)) jetons[[pos]] else list(type = "fin", val = "")
  prendre  <- function() { j <- voir(); pos <<- pos + 1; j }
  attendre <- function(v) if (prendre()$val != v) stop("« ", v, " » attendu")
  op <- function(o, g, d) list(t = "op", op = o, g = g, d = d)
  
  expr <- function() {
    n <- terme()
    while (voir()$val %in% c("+", "-")) { o <- prendre()$val; n <- op(o, n, terme()) }
    n
  }
  terme <- function() {
    n <- unaire()
    while (voir()$val %in% c("*", "/")) { o <- prendre()$val; n <- op(o, n, unaire()) }
    n
  }
  unaire <- function() {
    if (voir()$val == "-") { prendre(); return(op("-", list(t = "num", v = 0, synth = TRUE), unaire())) }
    if (voir()$val == "+") { prendre(); return(unaire()) }
    n <- primaire()
    while (voir()$val == "%") { prendre(); n <- op("/", n, list(t = "num", v = 100, synth = TRUE)) }
    if (voir()$val == "^") stop("puissance (^) non gérée par le moteur")
    n
  }
  primaire <- function() {
    j <- prendre()
    if (j$type == "num") return(list(t = "num", v = as.numeric(j$val)))
    if (j$type == "ref") return(list(t = "ref", txt = j$val))
    if (j$val == "(") { n <- expr(); attendre(")"); return(n) }
    if (j$type == "fonc") {
      nom <- toupper(j$val)
      if (!nom %in% c("SUM", "SOMME")) stop("fonction ", nom, " non gérée par le moteur")
      attendre("(")
      args <- list()
      if (voir()$val != ")") repeat {
        args[[length(args) + 1]] <- expr()
        if (voir()$val == ";") prendre() else break
      }
      attendre(")")
      return(list(t = "somme", args = args))
    }
    stop("élément inattendu « ", j$val, " »")
  }
  
  n <- expr()
  if (voir()$type != "fin") stop("opérateur « ", voir()$val, " » non géré par le moteur")
  n
}

# ---- 5.3 Réécrire l'arbre en chaîne gauche-à-droite -----------------------
nouveau_code <- function(conv) {
  conv$compteur <- conv$compteur + 1
  paste0(conv$prefixe, code_depuis_numero(conv$compteur))
}

code_cellule <- function(k, conv) {
  if (is.na(conv$codes[k])) stop("référence hors du déroulé")
  unname(conv$codes[k])
}

# SOMME(b:d ; f)  ->  b + c + d + f
deplier_somme <- function(n, conv) {
  noeuds <- list()
  for (a in n$args) {
    ref <- if (a$t == "ref") decoder_ref(a$txt, conv$feuille) else NULL
    if (!is.null(ref) && !anyNA(c(ref$c1, ref$r1, ref$c2, ref$r2)) &&
        (ref$c1 != ref$c2 || ref$r1 != ref$r2)) {
      if ((abs(ref$c2 - ref$c1) + 1) * (abs(ref$r2 - ref$r1) + 1) > 50) stop("plage trop grande dans SOMME")
      for (r in ref$r1:ref$r2) for (c in ref$c1:ref$c2) {
        k <- cle(ref$f, r, c)
        if (!is.na(conv$cx$index[k])) noeuds[[length(noeuds) + 1]] <- list(t = "cellule", cle = k)
      }
    } else {
      noeuds[[length(noeuds) + 1]] <- a
    }
  }
  if (length(noeuds) == 0) return(list(t = "num", v = 0, synth = TRUE))
  Reduce(function(g, d) list(t = "op", op = "+", g = g, d = d), noeuds)
}

# Un élément simple : code ou nombre. Sinon -> indicateur intermédiaire.
atome <- function(n, conv) {
  if (n$t == "num") {
    # Constante du fichier -> son code ; nombre ajouté par la conversion
    # (le 0 de « 0 - x », le 100 de « % ») -> reste écrit en clair
    code <- if (conv$avec_const && !isTRUE(n$synth)) code_constante(n$v, conv$cx) else NA
    return(if (is.na(code)) format_nombre(n$v) else paste0(conv$prefixe, code))
  }
  if (n$t == "cellule") return(code_cellule(n$cle, conv))
  if (n$t == "ref") {
    ref <- decoder_ref(n$txt, conv$feuille)
    if (is.null(ref) || anyNA(c(ref$c1, ref$r1, ref$c2, ref$r2)) ||
        ref$c1 != ref$c2 || ref$r1 != ref$r2) stop("plage utilisée hors d'une SOMME")
    return(code_cellule(cle(ref$f, ref$r1, ref$c1), conv))
  }
  conv$n_inter <- conv$n_inter + 1
  lib  <- paste0(conv$libelle, " (étape intermédiaire ", conv$n_inter, ")")
  code <- nouveau_code(conv)
  chaine <- en_chaine(n, conv)
  conv$lignes[[length(conv$lignes) + 1]] <- data.frame(
    `Libellé` = lib, Code = code, `Valeur ou Calcul` = chaine,
    Remarque = "Créé pour respecter la priorité des opérations", check.names = FALSE)
  code
}

en_chaine <- function(n, conv) {
  if (n$t == "somme") return(en_chaine(deplier_somme(n, conv), conv))
  if (n$t != "op") return(atome(n, conv))
  signe <- c("+" = "+", "-" = "-", "*" = "x", "/" = "/")[[n$op]]
  paste(en_chaine(n$g, conv), signe, atome(n$d, conv))   # gauche : chaîne ; droite : élément simple
}

# ---- 5.4 Réduction au minimum d'indicateurs -------------------------------
# Trois simplifications, répétées jusqu'à ce que plus rien ne bouge :
#   a) deux formules strictement identiques -> une seule ligne
#   b) une ligne qui recopie une autre (« x + 0 ») -> on pointe vers la source
#   c) une ligne que plus personne n'utilise (et qui n'est pas l'objectif)
# Les valeurs saisies ne sont jamais fusionnées : deux données qui valent 60
# aujourd'hui restent deux données différentes.

# Découpe un contenu en jetons. Un contenu vide donne zéro jeton : on ne peut
# donc pas écrire seq(1, length(j), by = 2), que R refuse quand length vaut 0.
jetons_de <- function(contenu) {
  if (length(contenu) != 1 || is.na(contenu) || !nzchar(trimws(contenu))) return(character(0))
  strsplit(trimws(contenu), "\\s+")[[1]]
}

# Positions des termes : 1, 3, 5... (les positions paires sont les opérateurs)
pos_termes <- function(j) seq_along(j)[c(TRUE, FALSE)]

termes_de <- function(contenu) {
  j <- jetons_de(contenu)
  j[pos_termes(j)]
}

# Remplace un code par un autre partout où il sert de terme
rediriger <- function(contenus, ancien, nouveau) {
  vapply(contenus, function(contenu) {
    j <- jetons_de(contenu)
    if (length(j) == 0) return(contenu)
    k <- pos_termes(j)
    j[k][j[k] == ancien] <- nouveau
    paste(j, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

# Retire d'une formule les termes nuls ajoutés ou retranchés.
# Seules ces deux positions sont neutres : « a + z » et « a - z » valent a,
# alors que « a x z » vaut 0 et « a / z » est une division par zéro. Un zéro
# en multiplication ou en division est donc conservé.
# Cas particulier : « z + a » se réduit à « a », mais « z - a » vaut -a et reste.
retirer_zeros <- function(contenu, nuls) {
  j <- jetons_de(contenu)
  repeat {
    k <- pos_termes(j)
    k <- k[j[k] %in% nuls]
    enlevable <- k[k == 1 & length(j) > 1 & j[pmin(2, length(j))] == "+" |
                     k > 1 & j[pmax(k - 1, 1)] %in% c("+", "-")]
    if (length(enlevable) == 0) break
    p <- enlevable[1]
    j <- j[-c(if (p == 1) c(1, 2) else c(p - 1, p))]
  }
  if (length(j) == 0) return("0")
  paste(j, collapse = " ")
}

simplifier_import <- function(tab, objectif, zeros = FALSE) {
  rapport <- list()
  noter <- function(k, motif, vers) {
    rapport[[length(rapport) + 1]] <<- data.frame(
      `Retiré` = paste0(tab$`Libellé`[k], " (", tab$Code[k], ")"),
      Motif = motif,
      `Remplacé par` = if (vers == "—") vers else
        paste0(tab$`Libellé`[match(vers, tab$Code)], " (", vers, ")"),
      check.names = FALSE)
  }
  repeat {
    n0 <- nrow(tab)
    calcul <- grepl(" ", tab$`Valeur ou Calcul`, fixed = TRUE)   # contient un opérateur
    
    # d) termes nuls : on les sort des additions et des soustractions
    if (zeros) {
      nuls <- tab$Code[!calcul &
                         !is.na(suppressWarnings(as.numeric(tab$`Valeur ou Calcul`))) &
                         suppressWarnings(as.numeric(tab$`Valeur ou Calcul`)) == 0]
      if (length(nuls) > 0) {
        neuf <- vapply(tab$`Valeur ou Calcul`, retirer_zeros, character(1),
                       nuls = nuls, USE.NAMES = FALSE)
        if (!identical(neuf, tab$`Valeur ou Calcul`)) {
          tab$`Valeur ou Calcul` <- neuf
          # une formule réduite à un seul terme redevient valide avec « + 0 »
          seul <- !grepl(" ", neuf, fixed = TRUE) & neuf %in% tab$Code
          tab$`Valeur ou Calcul`[seul] <- paste(neuf[seul], "+ 0")
          next
        }
      }
    }
    
    # a) formules identiques
    dbl <- which(calcul & duplicated(tab$`Valeur ou Calcul`))
    dbl <- dbl[tab$Code[dbl] != objectif]
    if (length(dbl) > 0) {
      k <- dbl[1]
      garde <- tab$Code[match(tab$`Valeur ou Calcul`[k], tab$`Valeur ou Calcul`)]
      noter(k, "Formule identique", garde)
      tab$`Valeur ou Calcul` <- rediriger(tab$`Valeur ou Calcul`, tab$Code[k], garde)
      tab <- tab[-k, , drop = FALSE]
      next
    }
    
    # b) simple recopie
    copie <- which(grepl("^\\S+ \\+ 0$", tab$`Valeur ou Calcul`) & tab$Code != objectif)
    copie <- copie[vapply(copie, function(k) termes_de(tab$`Valeur ou Calcul`[k])[1] %in% tab$Code, logical(1))]
    if (length(copie) > 0) {
      k <- copie[1]
      source <- termes_de(tab$`Valeur ou Calcul`[k])[1]
      noter(k, "Recopie d'un autre indicateur", source)
      tab$`Valeur ou Calcul` <- rediriger(tab$`Valeur ou Calcul`, tab$Code[k], source)
      tab <- tab[-k, , drop = FALSE]
      next
    }
    
    # c) plus utilisé
    utilises <- unique(unlist(lapply(tab$`Valeur ou Calcul`, termes_de)))
    inutile  <- which(!tab$Code %in% utilises & tab$Code != objectif)
    if (length(inutile) > 0) {
      k <- inutile[1]
      noter(k, "Plus utilisé par aucun calcul", "—")
      tab <- tab[-k, , drop = FALSE]
      next
    }
    if (nrow(tab) == n0) break
  }
  list(tab = tab, rapport = if (length(rapport)) do.call(rbind, rapport) else NULL)
}


# ---- 5.5 Contrôle de cohérence d'un tableau d'import ----------------------
# Vérifie, ligne par ligne, que chaque code cité existe et est défini plus haut.
controler_import <- function(tab) {
  if (is.null(tab) || nrow(tab) == 0) return(tab)
  vus <- character(0)
  statut <- vapply(seq_len(tab_n <- nrow(tab)), function(k) {
    jetons <- jetons_de(tab$`Valeur ou Calcul`[k])
    termes <- jetons[pos_termes(jetons)]
    termes <- termes[is.na(suppressWarnings(as.numeric(termes)))]   # on écarte les nombres
    absents <- setdiff(termes, tab$Code)
    dessous <- setdiff(setdiff(termes, vus), absents)
    vus <<- c(vus, tab$Code[k])
    if (length(jetons) == 0) return("Contenu vide")
    if (length(jetons) %% 2 == 0) return("Formule incomplète")
    if (length(absents) > 0) return(paste("Manque :", paste(absents, collapse = ", ")))
    if (length(dessous) > 0) return(paste("Défini plus bas :", paste(dessous, collapse = ", ")))
    "OK"
  }, character(1))
  cbind(tab, `Contrôle` = statut)
}


# ---- 5.6 Déroulé complet -> tableau d'import SIP ---------------------------
# ordre    : "calcul" = chaque code est défini avant d'être utilisé (sûr)
#            "code"   = tri par code (ne fonctionne que si SIP sait résoudre
#                       une formule qui cite un code défini plus bas)
# recoder  : réattribue les codes dans l'ordre du calcul. Les deux ordres
#            ci-dessus deviennent alors identiques.
vers_format_sip <- function(a, cx, prefixe = "", avec_const = TRUE,
                            ordre = "calcul", recoder = FALSE, reduire = FALSE,
                            zeros = FALSE) {
  conv <- new.env()
  conv$cx <- cx
  conv$prefixe  <- prefixe
  conv$avec_const <- avec_const
  conv$compteur <- nrow(cx$ind) + nrow(cx$const)   # codes libres : après indicateurs et constantes
  conv$lignes   <- list()
  conv$codes    <- character(0)
  
  ajouter <- function(lib, code, contenu, remarque) {
    conv$lignes[[length(conv$lignes) + 1]] <- data.frame(
      `Libellé` = lib, Code = code, `Valeur ou Calcul` = contenu,
      Remarque = remarque, check.names = FALSE)
  }
  valeur_num <- function(nd) {
    i <- unname(cx$index[nd$cle])
    if (is.na(i)) NA_real_ else suppressWarnings(as.numeric(cx$cl$valeur[i]))
  }
  
  # 1. Un code pour chaque cellule du déroulé
  details <- c(a$details_entrees, a$details_etapes)
  for (d in details) {
    nd <- d$nd
    if (nd$type != "cellule") next
    i_ind <- match(nd$c, cx$ind$col)
    conv$codes[nd$cle] <- if (nd$f == cx$feuille && nd$r == cx$ligne && !is.na(i_ind)) {
      paste0(prefixe, cx$ind$code[i_ind])
    } else {
      nouveau_code(conv)                 # paramètre, autre ligne, autre feuille
    }
  }
  
  # 2. Constantes -> mesures fixes (si l'option est cochée)
  if (avec_const) for (d in a$details_constantes) {
    ajouter(d$long, paste0(prefixe, d$court), d$valeur, "Nombre écrit dans les formules")
  }
  
  # 3. Données de départ -> mesures
  for (d in a$details_entrees) {
    if (d$nd$type != "cellule") next
    v <- valeur_num(d$nd)
    ajouter(d$long, conv$codes[[d$nd$cle]], if (is.na(v)) "" else format_nombre(v),
            if (is.na(v)) "Pas de valeur numérique : à compléter" else "")
  }
  
  # 4. Étapes -> calculs réécrits (ou valeur figée si non convertible)
  for (d in a$details_etapes) {
    code <- conv$codes[[d$nd$cle]]
    conv$feuille <- d$nd$f
    conv$libelle <- d$long
    conv$n_inter <- 0
    sauvegarde <- list(n = length(conv$lignes), compteur = conv$compteur)
    i <- unname(cx$index[d$nd$cle])
    
    res <- tryCatch(list(ok = TRUE, chaine = en_chaine(analyser_formule(cx$cl$formule[i]), conv)),
                    error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
    if (res$ok) {
      # SIP exige une alternance terme / opérateur : une formule réduite à un
      # seul terme (une cellule qui en recopie une autre) serait refusée.
      if (!grepl(" ", res$chaine, fixed = TRUE)) res$chaine <- paste(res$chaine, "+ 0")
      ajouter(d$long, code, res$chaine, "")
    } else {
      # on annule les intermédiaires créés avant l'erreur
      conv$lignes   <- conv$lignes[seq_len(sauvegarde$n)]
      conv$compteur <- sauvegarde$compteur
      v <- valeur_num(d$nd)
      ajouter(d$long, code, if (is.na(v)) "" else format_nombre(v),
              paste0("Valeur figée (", res$msg, ") : formule d'origine ", d$f_court))
    }
  }
  tab <- do.call(rbind, conv$lignes)   # ordre de construction = ordre de calcul
  rapport <- NULL
  
  # Une ligne sans contenu est ignorée par SIP et casse tout ce qui en dépend.
  # À faire avant la réduction, qui a besoin de lire chaque formule.
  vide <- is.na(tab$`Valeur ou Calcul`) | !nzchar(trimws(tab$`Valeur ou Calcul`))
  if (any(vide)) {
    tab$`Valeur ou Calcul`[vide] <- "0"
    tab$Remarque[vide] <- trimws(paste(tab$Remarque[vide], "Valeur absente, remplacée par 0"))
  }
  
  # Réduction : l'objectif est la dernière ligne construite
  if (reduire || zeros) {
    r <- simplifier_import(tab, tab$Code[nrow(tab)], zeros)
    tab <- r$tab; rapport <- r$rapport
  }
  
  # SIP rapproche les lignes par libellé : deux libellés identiques rendent
  # le rapprochement ambigu et la ligne est ignorée. On les distingue.
  doublon <- tab$`Libellé` %in% tab$`Libellé`[duplicated(tab$`Libellé`)]
  if (any(doublon)) {
    tab$`Libellé`[doublon] <- paste0(tab$`Libellé`[doublon], " [",
                                     substring(tab$Code[doublon], nchar(prefixe) + 1), "]")
    tab$Remarque[doublon] <- trimws(paste(tab$Remarque[doublon], "Libellé rendu unique"))
  }
  
  # Réattribution des codes suivant l'ordre des lignes
  if (recoder) {
    neufs <- paste0(prefixe, code_depuis_numero(seq_len(nrow(tab))))
    corr  <- setNames(neufs, tab$Code)
    tab$`Valeur ou Calcul` <- vapply(lapply(tab$`Valeur ou Calcul`, jetons_de),
                                     function(jetons) {
                                       # Un jeton sur deux est un terme, les autres sont des opérateurs.
                                       # Sans cette distinction, le « x » de la multiplication serait pris
                                       # pour le code de l'indicateur x et remplacé lui aussi.
                                       if (length(jetons) == 0) return("")
                                       k <- pos_termes(jetons)
                                       j <- jetons[k]
                                       jetons[k] <- ifelse(j %in% names(corr), corr[j], j)
                                       paste(jetons, collapse = " ")
                                     }, character(1))
    tab$Code <- unname(corr[tab$Code])
  }
  
  # Tri par code dans l'ordre a, b, ... z, aa, ab, ...
  # Un tri alphabétique simple placerait "aa" avant "b" : on trie donc
  # d'abord sur la longueur du code, puis sur les lettres.
  if (identical(ordre, "code")) {
    codes <- substring(tab$Code, nchar(prefixe) + 1)
    tab <- tab[order(nchar(codes), codes), ]
  }
  attr(tab, "rapport") <- rapport
  tab
}

# =============================================================================
# PARTIE 7 — Dossier data : métiers, années, services
# -----------------------------------------------------------------------------
# Arborescence attendue, à côté de app.R :
#   data/
#     SIP/            <- un dossier par métier
#       2024.ods      <- un fichier par année
#       2025.ods
#     SIE/
#       2025.ods
#
# Dans chaque fichier : une ligne d'en-tête (noms des indicateurs), puis une
# ligne par service. Une ligne est reconnue comme un service si sa première
# cellule remplie contient du texte et non un nombre.
# =============================================================================

# Dossier cherché par défaut. C'est un chemin RELATIF : R le résout à partir
# du dossier de travail (getwd()), qui n'est pas toujours celui de ce fichier.
# « Run App » de RStudio place bien le dossier de travail ici, mais un simple
# source() ou un lancement depuis la console, non. Le champ « Dossier data »
# de l'interface affiche le chemin réellement exploré.
RACINE_DATA <- "data"

# Chemin absolu correspondant à une saisie, sans échouer s'il n'existe pas
chemin_absolu <- function(racine) {
  if (!nzchar(racine)) return("")
  normalizePath(racine, winslash = "/", mustWork = FALSE)
}

# Liste des .ods du dossier, sous-dossiers compris (les deux organisations
# fonctionnent : data/SIP.ods, ou data/SIP/2024.ods)
fichiers_data <- function(racine) {
  if (!nzchar(racine) || !dir.exists(racine)) return(character(0))
  f <- list.files(racine, pattern = "\\.ods$", ignore.case = TRUE,
                  full.names = TRUE, recursive = TRUE)
  f[!startsWith(basename(f), "~") & !startsWith(basename(f), ".")]
}

# Inventaire : un classeur .ods par métier
scanner_data <- function(racine = RACINE_DATA) {
  f <- fichiers_data(racine)
  if (length(f) == 0) {
    return(data.frame(metier = character(0), chemin = character(0), stringsAsFactors = FALSE))
  }
  res <- data.frame(metier = tools::file_path_sans_ext(basename(f)), chemin = f,
                    stringsAsFactors = FALSE)
  res[order(res$metier), ]
}

# Signature du dossier : change dès qu'un fichier est ajouté, retiré ou modifié.
# C'est ce que Shiny compare pour savoir s'il doit relire (voir reactivePoll).
signature_data <- function(racine = RACINE_DATA) {
  f <- fichiers_data(racine)
  if (length(f) == 0) return(paste("vide", racine))
  paste(f, file.mtime(f), collapse = "|")
}

# Années disponibles dans un classeur = ses feuilles
annees_de <- function(cl) sort(unique(cl$feuille))

# --- Détection de la première colonne d'indicateurs -------------------------
# La colonne de départ change d'un métier et d'une année à l'autre : on la
# déduit du contenu plutôt que de la demander.
#
# Principe : on regarde, pour chaque colonne, ce que contiennent les lignes de
# service. Les colonnes d'identification contiennent du texte (une direction,
# un nom de service) ; les indicateurs contiennent des nombres ou des formules.
# On prend donc la colonne juste après la dernière colonne textuelle, puis on
# saute les colonnes entièrement vides qui servent de séparateur.
# Un numéro de département en colonne A ne gêne pas : il est à gauche d'une
# colonne textuelle, donc jamais retenu.
deviner_col_debut <- function(cl, feuille, ligne_entete) {
  ent <- cl[cl$feuille == feuille & cl$ligne == ligne_entete & nzchar(cl$texte), ]
  if (nrow(ent) == 0) return(1L)
  cols <- sort(unique(ent$col))
  
  don <- cl[cl$feuille == feuille & cl$ligne > ligne_entete & cl$col %in% cols &
              (!is.na(cl$formule) | nzchar(cl$texte)), ]
  est_nombre <- !is.na(suppressWarnings(as.numeric(sub(",", ".", don$texte, fixed = TRUE))))
  chiffre <- !is.na(don$formule) | est_nombre
  
  # Règle majoritaire : une colonne est « d'identification » si le texte y
  # domine. Un « NR » isolé au milieu d'une colonne de chiffres ne la fait
  # donc pas basculer, alors qu'une colonne de noms de service, si.
  bilan <- tapply(chiffre, don$col, function(v) sum(v) - sum(!v))
  textuelle <- as.integer(names(bilan))[bilan < 0]
  remplie   <- unique(don$col)
  
  depart <- if (length(textuelle) > 0) max(textuelle) + 1L else min(cols)
  candidats <- cols[cols >= depart]
  if (length(candidats) == 0) return(min(cols))
  garnies <- candidats[candidats %in% remplie]
  if (length(garnies) == 0) return(candidats[1])
  garnies[1]                                     # on saute les colonnes vides
}

# Lignes de service : celles qui ont du contenu dans les colonnes
# d'identification (cols_id, ex. le département, la direction, le service).
# Le nom affiché est la concaténation de ces cellules.
lignes_services <- function(cl, feuille, ligne_entete, cols_id) {
  vide <- data.frame(ligne = integer(0), nom = character(0), stringsAsFactors = FALSE)
  if (length(cols_id) == 0) return(vide)
  f <- cl[cl$feuille == feuille & cl$ligne > ligne_entete & cl$col %in% cols_id &
            nzchar(cl$texte), ]
  if (nrow(f) == 0) return(vide)
  f <- f[order(f$ligne, f$col), ]
  noms <- tapply(f$texte, f$ligne, paste, collapse = " — ")
  data.frame(ligne = as.integer(names(noms)), nom = unname(noms), stringsAsFactors = FALSE)
}

# Indicateurs d'une feuille : uniquement à partir de col_debut.
# Les colonnes de gauche servent à identifier le service, pas à calculer.
indicateurs_de <- function(cl, feuille, ligne_entete, col_debut = 1) {
  ent <- cl[cl$feuille == feuille & cl$ligne == ligne_entete & nzchar(cl$texte) &
              cl$col >= col_debut, ]
  ent <- ent[order(ent$col), ]
  if (nrow(ent) == 0) return(NULL)
  data.frame(col = ent$col, lettre = num_vers_col(ent$col), nom = ent$texte,
             code = code_depuis_numero(seq_len(nrow(ent))), stringsAsFactors = FALSE)
}

# Colonnes d'en-tête situées avant les indicateurs (candidates pour l'identification)
colonnes_id <- function(cl, feuille, ligne_entete, col_debut) {
  ent <- cl[cl$feuille == feuille & cl$ligne == ligne_entete & nzchar(cl$texte) &
              cl$col < col_debut, ]
  ent[order(ent$col), c("col", "texte")]
}

# Les colonnes d'identification sont retenues par NOM d'en-tête, pas par
# position : « Service » peut être en C une année et en D la suivante.
cols_par_nom <- function(cl, feuille, ligne_entete, col_debut, noms) {
  id <- colonnes_id(cl, feuille, ligne_entete, col_debut)
  if (nrow(id) == 0 || length(noms) == 0) return(integer(0))
  id$col[id$texte %in% noms]
}

# Contexte complet pour une ligne donnée d'un fichier déjà lu
contexte_de <- function(cl, feuille, ligne_entete, ligne, col_debut = 1) {
  ind <- indicateurs_de(cl, feuille, ligne_entete, col_debut)
  if (is.null(ind)) return(NULL)
  list(cl = cl, index = setNames(seq_len(nrow(cl)), cl$cle),
       feuille = feuille, ligne = ligne, ind = ind,
       const = constantes_du_fichier(cl, nrow(ind)))
}

# Nom de fichier sûr : "SIP 12e" -> "SIP_12e"
nom_sur <- function(x) gsub("_+", "_", gsub("[^A-Za-z0-9]+", "_", x))

`%||%` <- function(a, b) if (is.null(a) || !nzchar(a)) b else a

# Nom de feuille accepté par les tableurs : pas de : \\ / ? * [ ], 31 caractères
# au maximum, et pas deux fois le même dans un classeur.
nom_feuille <- function(x) {
  # Dans une classe de caractères, « ] » doit venir en premier et « \ » être
  # doublé, sinon la classe est mal lue et ne remplace rien.
  x <- gsub("[][/\\\\?*:]", " ", x)
  x <- trimws(substr(x, 1, 31))
  x[!nzchar(x)] <- "Service"
  make.unique(x, sep = " ")
}

# Écrit une liste de tableaux dans un seul classeur, une feuille par élément
ecrire_classeur <- function(tables, chemin) {
  noms <- nom_feuille(names(tables))
  for (k in seq_along(tables)) {
    readODS::write_ods(tables[[k]][, 1:3], chemin, sheet = noms[k], append = k > 1)
  }
  invisible(chemin)
}

# =============================================================================
# PARTIE 8 — Interface
# =============================================================================

ui <- page_sidebar(
  title = "Dépendances des indicateurs",
  theme = bs_theme(
    version = 5, bg = "#FFFFFF", fg = "#1D2733", primary = "#28527A",
    base_font = "'Segoe UI', system-ui, sans-serif",
    code_font = "Consolas, 'Courier New', monospace",
    "border-radius" = "3px"
  ),
  tags$head(tags$style(HTML("
    #arbre { white-space: pre; overflow-x: auto; font-size: 13px; line-height: 1.5;
             background: #F6F8FA; border: 1px solid #E1E6EB; }
    .table td, .table th { vertical-align: top; font-size: 14px; }
    .table td:first-child { color: #28527A; font-weight: 600; }
    h6 { margin-top: 1.2rem; color: #28527A; }
    .boite-choix { max-height: 220px; overflow-y: auto; border: 1px solid #E1E6EB;
                   padding: 8px 12px; background: #F6F8FA; }
    .boite-choix .checkbox-inline { width: 15rem; margin-left: 0; }
    .alerte { border-left: 3px solid #B3261E; background: #FCEEEC; padding: 8px 12px;
              margin: 10px 0; font-size: 14px; }
    .ok { border-left: 3px solid #2E7D32; background: #EFF6EF; padding: 8px 12px;
          margin: 10px 0; font-size: 14px; }
    .vide { color: #5B6773; max-width: 60ch; }
  "))),
  
  sidebar = sidebar(
    width = 320,
    radioButtons("source", "Source des données",
                 choices = c("Dossier data" = "data", "Fichier isolé" = "fichier"),
                 selected = "data"),
    conditionalPanel("input.source == 'fichier'",
                     fileInput("fichier", "Classeur Calc (.ods)", accept = ".ods",
                               buttonLabel = "Parcourir…", placeholder = "Aucun fichier")),
    conditionalPanel("input.source == 'data'",
                     textInput("racine", "Dossier data", value = RACINE_DATA),
                     uiOutput("etat_data"),
                     selectInput("metier", "Métier", choices = NULL)),
    checkboxGroupInput("annees", "Années (feuilles)", choices = character(0)),
    numericInput("ligne_entete", "Ligne des noms d'indicateurs", value = 1, min = 1),
    selectizeInput("cols_id", "Colonnes identifiant le service", choices = NULL,
                   multiple = TRUE, options = list(placeholder = "ex. Service")),
    uiOutput("etat_cols_id"),
    selectizeInput("services", "Services", choices = NULL, multiple = TRUE,
                   options = list(placeholder = "Choisir un ou plusieurs services")),
    selectizeInput("objectif", "Indicateur objectif", choices = NULL,
                   options = list(placeholder = "Choisir un indicateur")),
    checkboxInput("auto_col", "Détecter la colonne de départ pour chaque année", value = TRUE),
    conditionalPanel("!input.auto_col",
                     textInput("col_debut", "Première colonne d'indicateurs", value = "A",
                               placeholder = "ex. M")),
    actionButton("generer", "Générer les tableaux d'import", class = "btn-primary"),
    downloadButton("export", "Exporter le déroulé (CSV)")
  ),
  
  navset_card_underline(
    nav_panel("Déroulé des calculs",
              uiOutput("resume"),
              uiOutput("titre_entrees"), tableOutput("entrees"),
              uiOutput("titre_constantes"), tableOutput("constantes"),
              uiOutput("titre_etapes"),  tableOutput("etapes")),
    nav_panel("Arbre", verbatimTextOutput("arbre")),
    nav_panel("Codes des indicateurs", tableOutput("codes")),
    nav_panel("Tableaux générés",
              uiOutput("resume_lot"),
              selectInput("apercu_lot", "Aperçu", choices = NULL),
              downloadButton("zip_lot", "Télécharger le classeur d'import"),
              downloadButton("un_lot", "Télécharger seulement l'aperçu (.ods)"),
              tableOutput("table_lot")),
    nav_panel("Export vers Espace Performance",
              p(class = "vide", "Chaque ligne du déroulé devient un indicateur SIP. Les formules sont réécrites pour un calcul de gauche à droite ; des étapes intermédiaires sont ajoutées quand la priorité des opérations l'exige."),
              textInput("prefixe", "Préfixe des codes (lettres, facultatif)", value = "",
                        placeholder = "ex. sc pour obtenir sca, scb…"),
              checkboxInput("const_sip", "Exporter les nombres des formules comme constantes", value = FALSE),
              checkboxInput("recoder_sip", "Réattribuer les codes dans l'ordre du calcul", value = FALSE),
              checkboxInput("reduire_sip", "Réduire au minimum d'indicateurs", value = FALSE),
              checkboxInput("zeros_sip", "Retirer les indicateurs qui valent zéro", value = FALSE),
              radioButtons("ordre_sip", "Ordre des lignes du fichier",
                           choices = c("Ordre de calcul (recommandé)" = "calcul",
                                       "Par code (alphabétique)" = "code"),
                           selected = "calcul"),
              uiOutput("titre_rapport"), tableOutput("rapport_sip"),
              h6("Lignes à exporter"),
              div(class = "boite-choix",
                  checkboxGroupInput("garder_sip", NULL, choices = character(0), inline = TRUE)),
              div(actionButton("tout_sip", "Tout cocher", class = "btn-sm"),
                  actionButton("rien_sip", "Tout décocher", class = "btn-sm")),
              uiOutput("alerte_sip"),
              downloadButton("export_sip", "Télécharger le fichier d'import SIP (.ods)"),
              h6("Aperçu"),
              tableOutput("apercu_sip"))
  )
)


server <- function(input, output, session) {
  
  # --- Lecture du fichier ----------------------------------------------------
  # Inventaire du dossier data, relu dès qu'un fichier bouge (toutes les 3 s)
  racine <- reactive(if (isTruthy(input$racine)) input$racine else RACINE_DATA)
  
  catalogue <- reactivePoll(3000, session,
                            checkFunc = function() signature_data(racine()),
                            valueFunc = function() scanner_data(racine()))
  
  # Diagnostic : ce que l'outil voit réellement, chemin absolu à l'appui
  output$etat_data <- renderUI({
    ch <- chemin_absolu(racine())
    n  <- nrow(catalogue())
    if (!dir.exists(racine())) {
      return(div(class = "alerte", "Dossier introuvable : ", tags$code(ch),
                 tags$br(), "Dossier de travail actuel : ", tags$code(getwd())))
    }
    if (n == 0) return(div(class = "alerte", "Aucun fichier .ods dans ", tags$code(ch)))
    div(class = "ok", n, " classeur(s) trouvé(s) dans ", tags$code(ch))
  })
  
  observeEvent(catalogue(), {
    choix <- catalogue()$metier
    updateSelectInput(session, "metier", choices = choix,
                      selected = if (isTruthy(input$metier) && input$metier %in% choix) input$metier else choix[1])
  })
  
  # Classeur du métier choisi (ou fichier déposé) : une seule lecture pour
  # toutes les années, puisque chaque année est une feuille du même fichier
  classeur <- reactive({
    ch <- if (identical(input$source, "fichier")) {
      req(input$fichier); input$fichier$datapath
    } else {
      req(input$metier)
      cat_ <- catalogue(); cat_$chemin[cat_$metier == input$metier][1]
    }
    req(ch)
    tryCatch(lire_ods(ch), error = function(e) {
      showNotification(paste("Lecture impossible :", conditionMessage(e)), type = "error")
      NULL
    })
  })
  cellules <- classeur
  
  # Années = feuilles du classeur
  observeEvent(classeur(), {
    cl <- classeur(); req(cl)
    an <- annees_de(cl)
    updateCheckboxGroupInput(session, "annees", choices = an,
                             selected = if (length(intersect(an, input$annees))) intersect(an, input$annees)
                             else utils::tail(an, 1))
  })
  
  # Année de référence : la première cochée. Elle alimente les listes et les
  # onglets Déroulé / Arbre / Codes.
  annee_ref <- reactive({ req(input$annees); input$annees[1] })
  
  # Colonne de départ d'une année donnée : détectée, ou imposée à la main
  col_debut_de <- function(cl, feuille) {
    if (isTRUE(input$auto_col) || !isTruthy(input$col_debut)) {
      return(deviner_col_debut(cl, feuille, input$ligne_entete))
    }
    l <- gsub("[^A-Za-z]", "", input$col_debut)
    if (!nzchar(l)) 1L else as.integer(col_vers_num(l))
  }
  col_debut <- reactive({
    cl <- classeur(); req(cl, input$ligne_entete)
    col_debut_de(cl, annee_ref())
  })
  
  # Le champ manuel est pré-rempli avec la colonne détectée
  observeEvent(col_debut(), {
    if (isTRUE(input$auto_col)) updateTextInput(session, "col_debut", value = num_vers_col(col_debut()))
  })
  
  # Colonnes d'identification proposées : les en-têtes à gauche des indicateurs
  observeEvent(list(classeur(), annee_ref(), input$ligne_entete, col_debut()), {
    cl <- classeur(); req(cl, input$ligne_entete)
    id <- colonnes_id(cl, annee_ref(), input$ligne_entete, col_debut())
    # Attention : paste0(character(0), " — ") renvoie " — " et non character(0),
    # donc il faut traiter le cas « aucune colonne à gauche » séparément.
    if (nrow(id) == 0) {
      updateSelectizeInput(session, "cols_id", choices = character(0), selected = character(0))
      return(invisible())
    }
    # Aucune colonne n'est proposée : seule la sélection de l'utilisateur
    # compte, et elle peut rester vide.
    choix <- setNames(id$texte, paste0(num_vers_col(id$col), " — ", id$texte))
    updateSelectizeInput(session, "cols_id", choices = choix,
                         selected = intersect(id$texte, input$cols_id))
  })
  
  output$etat_cols_id <- renderUI({
    req(identical(input$source, "data") || isTruthy(input$fichier))
    if (length(input$cols_id) == 0) {
      div(class = "alerte", "Choisis au moins une colonne d'identification pour voir la liste des services.")
    } else if (nrow(services_ref()) == 0) {
      div(class = "alerte", "Aucun service trouvé avec ces colonnes. Vérifie la ligne d'en-tête.")
    }
  })
  
  # Services de l'année de référence
  services_ref <- reactive({
    cl <- classeur(); req(cl, input$ligne_entete)
    cols <- cols_par_nom(cl, annee_ref(), input$ligne_entete, col_debut(), input$cols_id)
    lignes_services(cl, annee_ref(), input$ligne_entete, cols)
  })
  observeEvent(services_ref(), {
    sv <- services_ref()
    updateSelectizeInput(session, "services", choices = sv$nom,
                         selected = intersect(sv$nom, input$services))
  })
  
  ligne_active <- reactive({
    sv <- services_ref(); req(length(input$services) > 0)
    sv$ligne[match(input$services[1], sv$nom)]
  })
  
  # Ligne d'en-tête proposée : la première ligne remplie de l'année de référence
  observeEvent(list(classeur(), annee_ref()), {
    cl <- classeur(); req(cl)
    f <- cl[cl$feuille == annee_ref(), ]
    req(nrow(f) > 0)
    updateNumericInput(session, "ligne_entete", value = min(f$ligne))
  })
  
  # --- Contexte : indicateurs + codes a, b, c... ------------------------------
  ctx <- reactive({
    cl <- classeur(); req(cl, input$ligne_entete, ligne_active())
    ent <- cl[cl$feuille == annee_ref() & cl$ligne == input$ligne_entete &
                nzchar(cl$texte) & cl$col >= col_debut(), ]
    ent <- ent[order(ent$col), ]
    shiny::validate(shiny::need(nrow(ent) > 0, "Aucun nom d'indicateur sur la ligne d'en-tête choisie. Modifiez « Ligne des noms d'indicateurs »."))
    
    ind <- data.frame(col = ent$col, lettre = num_vers_col(ent$col), nom = ent$texte,
                      code = code_depuis_numero(seq_len(nrow(ent))), stringsAsFactors = FALSE)
    list(cl = cl, index = setNames(seq_len(nrow(cl)), cl$cle),
         feuille = annee_ref(), ligne = ligne_active(), ind = ind,
         const = constantes_du_fichier(cl, nrow(ind)))
  })
  
  observeEvent(ctx(), {
    ind <- ctx()$ind
    choix <- setNames(ind$code, paste0("(", ind$code, ") ", ind$nom))
    garde <- if (isTruthy(input$objectif) && input$objectif %in% ind$code) input$objectif else ""
    updateSelectizeInput(session, "objectif", choices = choix, selected = garde)
  })
  
  objectif_nom <- reactive({
    cx <- ctx(); req(input$objectif %in% cx$ind$code)
    cx$ind$nom[cx$ind$code == input$objectif]
  })
  
  # --- Analyse de l'objectif --------------------------------------------------
  analyse <- reactive({
    cx <- ctx(); req(input$objectif %in% cx$ind$code)
    col <- cx$ind$col[cx$ind$code == input$objectif]
    explorer(noeud_cellule(cx$feuille, cx$ligne, col), cx)
  })
  
  # --- Affichages -------------------------------------------------------------
  output$resume <- renderUI({
    if (is.null(classeur())) {
      return(p(class = "vide", "Choisissez un métier, une année et un service dans le panneau de gauche."))
    }
    cx <- ctx()
    if (!isTruthy(input$objectif)) return(p(class = "vide", "Choisissez l'indicateur objectif."))
    a <- analyse()
    nom <- cx$ind$nom[cx$ind$code == input$objectif]
    n_e <- if (is.null(a$etapes)) 0 else nrow(a$etapes)
    n_d <- if (is.null(a$entrees)) 0 else nrow(a$entrees)
    n_k <- if (is.null(a$constantes)) 0 else nrow(a$constantes)
    if (n_e == 0) return(p(strong(nom), " n'est pas calculé : c'est une donnée saisie en ligne ", cx$ligne, "."))
    p("Objectif ", strong(paste0("(", input$objectif, ") ", nom)), " en ligne ", cx$ligne, " : ",
      n_d, " données de départ, ", n_k, " constantes, ", n_e, " étapes de calcul.")
  })
  
  output$titre_entrees <- renderUI({ req(analyse()$entrees); h6("Données de départ") })
  output$titre_constantes <- renderUI({ req(analyse()$constantes); h6("Constantes (nombres écrits dans les formules)") })
  output$constantes <- renderTable(analyse()$constantes, striped = TRUE, width = "100%")
  output$titre_etapes  <- renderUI({ req(analyse()$etapes);  h6("Étapes de calcul, dans l'ordre") })
  output$entrees <- renderTable(analyse()$entrees, striped = TRUE, width = "100%")
  output$etapes  <- renderTable(analyse()$etapes,  striped = TRUE, width = "100%")
  output$arbre   <- renderText(paste(analyse()$arbre, collapse = "\n"))
  
  output$codes <- renderTable({
    cx <- ctx()
    formules <- vapply(cx$ind$col, function(c) {
      i <- unname(cx$index[cle(cx$feuille, cx$ligne, c)])
      if (is.na(i)) NA_character_ else traduire(cx$cl$formule[i], cx$feuille, cx, "court")
    }, character(1))
    rbind(
      data.frame(Code = cx$ind$code, Colonne = cx$ind$lettre, Indicateur = cx$ind$nom,
                 Type = ifelse(is.na(formules), "Saisie", "Calcul"),
                 Formule = ifelse(is.na(formules), "", formules), check.names = FALSE),
      data.frame(Code = cx$const$code, Colonne = rep("", nrow(cx$const)),
                 Indicateur = paste("Constante", cx$const$texte),
                 Type = rep("Constante", nrow(cx$const)), Formule = cx$const$texte, check.names = FALSE)
    )
  }, striped = TRUE, width = "100%")
  
  # --- Export vers SIP -----------------------------------------------------
  # Tableau complet, avant la sélection des lignes
  sip_complet <- reactive({
    prefixe <- gsub("[^a-z]", "", tolower(input$prefixe))
    vers_format_sip(analyse(), ctx(), prefixe, isTRUE(input$const_sip),
                    if (isTruthy(input$ordre_sip)) input$ordre_sip else "calcul",
                    isTRUE(input$recoder_sip), isTRUE(input$reduire_sip),
                    isTRUE(input$zeros_sip))
  })
  output$titre_rapport <- renderUI({ req(attr(sip_complet(), "rapport")); h6("Indicateurs retirés") })
  output$rapport_sip   <- renderTable(attr(sip_complet(), "rapport"), striped = TRUE, width = "100%")
  
  # La liste des cases à cocher suit le tableau ; on garde les choix déjà faits
  observeEvent(sip_complet(), {
    t <- sip_complet()
    choix <- setNames(t$Code, paste0(t$`Libellé`, " (", t$Code, ")"))
    ancien <- input$garder_sip
    updateCheckboxGroupInput(session, "garder_sip", choices = choix, inline = TRUE,
                             selected = if (is.null(ancien)) t$Code else intersect(t$Code, ancien))
  })
  observeEvent(input$tout_sip, updateCheckboxGroupInput(session, "garder_sip",
                                                        selected = sip_complet()$Code))
  observeEvent(input$rien_sip,  updateCheckboxGroupInput(session, "garder_sip",
                                                         selected = character(0)))
  
  # Tableau retenu + contrôle recalculé à chaque changement de sélection
  import_sip <- reactive({
    t <- sip_complet()
    controler_import(t[t$Code %in% input$garder_sip, , drop = FALSE])
  })
  
  output$alerte_sip <- renderUI({
    t <- import_sip()
    if (is.null(t) || nrow(t) == 0) return(div(class = "alerte", "Aucune ligne sélectionnée."))
    ko <- t[t$`Contrôle` != "OK", , drop = FALSE]
    if (nrow(ko) == 0) return(div(class = "ok", "Tous les calculs sont complets."))
    div(class = "alerte",
        strong(nrow(ko), if (nrow(ko) > 1) " calculs ne fonctionneront pas :" else " calcul ne fonctionnera pas :"),
        tags$ul(lapply(seq_len(nrow(ko)), function(k)
          tags$li(paste0(ko$`Libellé`[k], " (", ko$Code[k], ") — ", ko$`Contrôle`[k])))))
  })
  
  output$apercu_sip <- renderTable(import_sip(), striped = TRUE, width = "100%")
  output$export_sip <- downloadHandler(
    filename = function() paste0("import_", input$objectif, ".ods"),
    content  = function(fichier) readODS::write_ods(import_sip()[, 1:3], fichier)
  )
  
  # --- Génération par lot (un tableau par service et par année) -------------
  # eventReactive : ne se déclenche qu'au clic sur le bouton, jamais tout seul
  lots <- eventReactive(input$generer, {
    req(input$annees, input$services, input$objectif)
    cl <- classeur(); req(cl)
    prefixe <- gsub("[^a-z]", "", tolower(input$prefixe))
    res <- list(); soucis <- character(0)
    
    withProgress(message = "Génération en cours", value = 0, {
      n <- length(input$annees) * length(input$services)
      for (an in input$annees) {
        # La colonne de départ est recalculée pour chaque année : elle peut
        # bouger d'une feuille à l'autre.
        cd  <- col_debut_de(cl, an)
        ind <- indicateurs_de(cl, an, input$ligne_entete, cd)
        if (is.null(ind)) { soucis <- c(soucis, paste(an, ": pas d'en-tête")); next }
        
        # L'objectif est retrouvé par son NOM : son code peut différer si le
        # nombre de colonnes change d'une année à l'autre.
        col <- ind$col[ind$nom == objectif_nom()]
        if (length(col) == 0) {
          soucis <- c(soucis, paste0(an, " : indicateur « ", objectif_nom(), " » absent")); next
        }
        cols <- cols_par_nom(cl, an, input$ligne_entete, cd, input$cols_id)
        sv <- lignes_services(cl, an, input$ligne_entete, cols)
        
        for (nom in input$services) {
          incProgress(1 / n, detail = paste(an, "—", nom))
          lg <- sv$ligne[match(nom, sv$nom)]
          if (is.na(lg)) { soucis <- c(soucis, paste0(an, " : service « ", nom, " » absent")); next }
          cx <- contexte_de(cl, an, input$ligne_entete, lg, cd)
          t <- tryCatch({
            a <- explorer(noeud_cellule(an, lg, col[1]), cx)
            controler_import(vers_format_sip(a, cx, prefixe, isTRUE(input$const_sip),
                                             input$ordre_sip, isTRUE(input$recoder_sip),
                                             isTRUE(input$reduire_sip), isTRUE(input$zeros_sip)))
          }, error = function(e) { soucis <<- c(soucis, paste0(an, " / ", nom, " : ",
                                                               conditionMessage(e))); NULL })
          if (!is.null(t)) res[[paste0(an, " — ", nom)]] <- t
        }
      }
    })
    list(tables = res, soucis = soucis)
  })
  
  observeEvent(lots(), {
    updateSelectInput(session, "apercu_lot", choices = names(lots()$tables))
  })
  
  output$resume_lot <- renderUI({
    if (!isTruthy(input$generer) || input$generer == 0) {
      return(p(class = "vide", "Choisis un métier, une ou plusieurs années et un ou plusieurs services, puis clique sur « Générer les tableaux d'import »."))
    }
    l <- lots()
    ko <- sum(vapply(l$tables, function(t) sum(t$`Contrôle` != "OK"), numeric(1)))
    tagList(
      p(length(l$tables), " tableau(x) généré(s), un par service et par année."),
      if (length(l$soucis) > 0)
        div(class = "alerte", strong("Non générés :"),
            tags$ul(lapply(l$soucis, tags$li))),
      if (ko > 0) div(class = "alerte", ko, " ligne(s) en anomalie, voir la colonne Contrôle.")
      else div(class = "ok", "Tous les calculs sont complets.")
    )
  })
  
  output$table_lot <- renderTable({
    req(input$apercu_lot)
    lots()$tables[[input$apercu_lot]]
  }, striped = TRUE, width = "100%")
  
  output$un_lot <- downloadHandler(
    filename = function() paste0("import_", nom_sur(input$apercu_lot), ".ods"),
    content  = function(fichier) {
      readODS::write_ods(lots()$tables[[input$apercu_lot]][, 1:3], fichier)
    }
  )
  
  # Un classeur par année, avec une feuille par service. Si plusieurs années
  # sont demandées, les classeurs sont regroupés dans un .zip.
  classeurs_lot <- reactive({
    l <- lots()$tables
    req(length(l) > 0)
    annees <- sub(" — .*$", "", names(l))
    services <- sub("^.*? — ", "", names(l))
    dossier <- file.path(tempdir(), paste0("lot_", as.integer(Sys.time())))
    dir.create(dossier, showWarnings = FALSE)
    vapply(unique(annees), function(an) {
      k <- which(annees == an)
      tables <- setNames(l[k], services[k])
      f <- file.path(dossier, paste0("import_", nom_sur(input$metier %||% "lot"),
                                     "_", nom_sur(an), ".ods"))
      ecrire_classeur(tables, f)
    }, character(1))
  })
  
  output$zip_lot <- downloadHandler(
    filename = function() {
      n <- length(unique(sub(" — .*$", "", names(lots()$tables))))
      paste0("import_", nom_sur(input$metier %||% "lot"), if (n > 1) ".zip" else ".ods")
    },
    content = function(fichier) {
      f <- classeurs_lot()
      if (length(f) == 1) { file.copy(f, fichier, overwrite = TRUE); return(invisible()) }
      # zip::zip évite de dépendre d'un programme zip installé sur le poste
      if (requireNamespace("zip", quietly = TRUE)) {
        zip::zip(fichier, basename(f), root = dirname(f[1]))
      } else {
        utils::zip(fichier, f, flags = "-j9X")
      }
    }
  )
  
  output$export <- downloadHandler(
    filename = function() paste0("deroule_", input$objectif, ".csv"),
    content  = function(fichier) {
      a <- analyse()
      e <- a$entrees; s <- a$etapes; k <- a$constantes
      lignes <- rbind(
        if (!is.null(k)) data.frame(Ordre = "", Type = "Constante", `Réf.` = k$`Réf.`,
                                    `Libellé` = k$`Libellé`, `Calcul (codes)` = "", `Calcul (noms)` = "",
                                    Valeur = k$Valeur, check.names = FALSE),
        if (!is.null(e)) data.frame(Ordre = "", Type = "Donnée de départ", `Réf.` = e$`Réf.`,
                                    `Libellé` = e$`Libellé`, `Calcul (codes)` = "", `Calcul (noms)` = "",
                                    Valeur = e$Valeur, check.names = FALSE),
        if (!is.null(s)) data.frame(Ordre = s$`Étape`, Type = "Calcul", `Réf.` = s$`Réf.`,
                                    `Libellé` = s$`Libellé`, `Calcul (codes)` = s$`Calcul (codes)`,
                                    `Calcul (noms)` = s$`Calcul (noms)`, Valeur = s$`Résultat`,
                                    check.names = FALSE)
      )
      write.csv2(lignes, fichier, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
}

shinyApp(ui, server)
