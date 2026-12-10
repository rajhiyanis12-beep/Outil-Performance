# =====================================================================
#  Utilisateurs_V4.R  --  qui se connecte, et a quoi il a droit
# ---------------------------------------------------------------------
#  AUCUNE ligne de Shiny dans ce fichier.
#
#  Chargement (apres tous les modules précédents) :
#      source("Moteur_V4.R")
#      source("Historique_V4.R")
#      source("Referentiel_V4.R")
#      source("Directions_V4.R")
#      source("Annees_V4.R")
#      source("Import_V4.R")
#      source("Utilisateurs_V4.R")
#  Verification :  tester_utilisateurs()
#
#  CE QUE CE MODULE NE FAIT PAS
#  Il n'apporte AUCUNE sécurité reelle. L'outil tourne sur le poste de
#  l'utilisateur, sans serveur ni chiffrement : quiconque a accès au
#  dossier peut lire le fichier des utilisateurs, ou modifier le code
#  pour contourner l'écran de connexion. Ce module sert a IDENTIFIER qui
#  travaille sur quel périmètre - pour la tracabilite des versions
#  enregistrees, et pour eviter qu'un chef de service ne se retrouve,
#  par erreur, a modifier les indicateurs d'un autre service - pas a
#  empecher un accès malveillant. La vraie protection contre un accès
#  non autorise est un hebergement avec une authentification serveur,
#  hors de portee de ce fichier.
#
#  Cela dit, les mots de passe sont enregistres HACHES, jamais en clair :
#  la protection d'ensemble a ses limites, ce n'est pas une raison
#  d'ecrire un mauvais reflexe dans le code.
#
#  DEUX ROLES
#    admin   voit et modifie tout : arborescence, années, indicateurs,
#            import, gestion des autres utilisateurs.
#    chef    limite a SES périmètres assignes, et a l'interieur de
#            ceux-ci, aux seuls onglets Simulation et Evolution - jamais
#            la definition des indicateurs, l'historique ou
#            l'arborescence. Seule la DERNIERE année existante de son
#            périmètre lui est modifiable : les années anterieures sont
#            automatiquement en consultation, même sans verrou explicite
#            pose dessus - une année déjà restituee, et suivie d'une
#            année plus recente, ne doit plus bouger.
# =====================================================================

if (!requireNamespace("digest", quietly = TRUE)) {
  stop('Paquet manquant. install.packages("digest")', call. = FALSE)
}

DOSSIER_VERSIONS_UTILISATEURS <- "versions_utilisateurs"


## ------------------------------------------------------------------ ##
##  1. MOTS DE PASSE                                                   ##
## ------------------------------------------------------------------ ##

# Un sel aleatoire different pour chaque utilisateur : deux personnes
# choisissant le même mot de passe n'auront jamais le même hash
# enregistre, et un même utilisateur qui change de mot de passe change
# aussi de sel.
nouveau_sel <- function() {
  paste(sample(c(letters, LETTERS, 0:9), 16, replace = TRUE), collapse = "")
}

hacher_mot_de_passe <- function(mdp, sel) {
  digest::digest(paste0(sel, mdp), algo = "sha256")
}

mot_de_passe_correct <- function(mdp, sel, hash) {
  identical(hacher_mot_de_passe(mdp, sel), hash)
}


## ------------------------------------------------------------------ ##
##  2. ROLES ET CONSTRUCTEUR                                           ##
## ------------------------------------------------------------------ ##

valider_role <- function(role) {
  identical(role, "admin") || identical(role, "chef")
}

# Les onglets de l'outil, tels que l'interface les nomme en interne.
# "direction" n'est pas un onglet de l'outil de simulation lui-même :
# c'est un écran a part, une vue consolidee a travers plusieurs
# périmètres (voir agreger_perimetres, Analyse_V4.R) - mais il suit la
# même règle d'accès que les autres, via ce même champ. Un admin les
# voit TOUJOURS tous, quoi que contienne son propre champ onglets -
# jamais de risque qu'un admin se retrouve bloque par une configuration
# malheureuse de son propre compte. Un chef de service, lui, ne voit
# que ceux listes ici : c'est ce champ qui rend les accès
# configurables librement depuis l'écran Utilisateurs, plutot que fige
# sur "Simulation et Evolution" pour tout le monde.
ONGLETS_VALIDES <- c("simulation", "evolution", "indicateurs", "historique", "direction")

valider_onglets <- function(onglets) {
  onglets <- as.character(unlist(onglets))
  length(onglets) == 0 || all(onglets %in% ONGLETS_VALIDES)
}

# Onglets accessibles a cet utilisateur pour CET onglet precis. Un
# admin a toujours TRUE ; un chef, seulement si l'onglet figure dans sa
# liste ; NULL (personne de connecte) toujours FALSE.
onglet_autorise <- function(utilisateur, onglet) {
  if (is.null(utilisateur)) return(FALSE)
  if (identical(utilisateur$role, "admin")) return(TRUE)
  onglet %in% utilisateur$onglets
}

# L'identifiant de connexion suit la même forme que les codes
# d'indicateur (valider_id_indicateur, dans Moteur_V4.R) : une
# lettre pour commencer, puis lettres, chiffres ou soulignes. Pas de
# raison d'avoir deux règles differentes pour deux sortes de codes
# techniques dans le même outil.
utilisateur <- function(id, nom, role, mdp, perimetres = character(0),
                        onglets = NULL) {
  if (!valider_role(role)) stop("Rôle invalide : 'admin' ou 'chef'.", call. = FALSE)
  if (is.null(onglets)) {
    onglets <- if (identical(role, "admin")) ONGLETS_VALIDES
               else c("simulation", "evolution")
  }
  onglets <- as.character(unlist(onglets))
  if (!valider_onglets(onglets)) {
    stop("Onglet invalide : choisir parmi simulation, evolution, indicateurs, historique, direction.",
         call. = FALSE)
  }
  sel <- nouveau_sel()
  list(id = as.character(id), nom = as.character(nom), role = role,
       sel = sel, hash = hacher_mot_de_passe(mdp, sel),
       perimetres = as.character(unlist(perimetres)),
       onglets = onglets)
}


## ------------------------------------------------------------------ ##
##  3. MODIFICATION DE LA LISTE DES UTILISATEURS                       ##
## ------------------------------------------------------------------ ##

# trouver() et position() viennent de Referentiel_V4.R : elles sont
# generiques sur toute liste d'objets portant un champ $id, pas
# spécifiques a l'arborescence métier. Les reutiliser ici evite de
# dupliquer la même recherche une troisieme fois dans l'outil.

ajouter_utilisateur <- function(liste, id, nom, role, mdp, perimetres = character(0),
                                onglets = NULL) {
  if (!valider_id_indicateur(id)) {
    stop("Identifiant invalide : une lettre pour commencer, puis lettres, chiffres ou _.",
         call. = FALSE)
  }
  if (!is.null(trouver(liste, id))) {
    stop(paste0("L'utilisateur ", id, " existe deja."), call. = FALSE)
  }
  if (!nzchar(trimws(nom))) stop("Le nom est obligatoire.", call. = FALSE)
  if (!nzchar(mdp)) stop("Le mot de passe est obligatoire.", call. = FALSE)
  liste[[length(liste) + 1]] <- utilisateur(id, trimws(nom), role, mdp, perimetres, onglets)
  liste
}

renommer_utilisateur <- function(liste, id, nom) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  if (!nzchar(trimws(nom))) stop("Le nom est obligatoire.", call. = FALSE)
  liste[[k]]$nom <- trimws(nom)
  liste
}

# Change l'IDENTIFIANT DE CONNEXION lui-même (la cle du compte) - pas
# son nom affiche, voir renommer_utilisateur() pour ca. Memes règles de
# format qu'a la creation (valider_id_indicateur, Moteur_V4.R), et
# refus si l'identifiant vise est déjà pris par un AUTRE compte -
# jamais par celui qu'on renomme lui-même, pour pouvoir "changer" un
# identifiant en lui-même sans erreur inutile.
changer_identifiant_utilisateur <- function(liste, ancien_id, nouvel_id) {
  k <- position(liste, ancien_id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  nouvel_id <- trimws(nouvel_id)
  if (!valider_id_indicateur(nouvel_id)) {
    stop("Identifiant invalide : une lettre pour commencer, puis lettres, chiffres ou _.",
         call. = FALSE)
  }
  if (!identical(nouvel_id, ancien_id) && !is.null(trouver(liste, nouvel_id))) {
    stop(paste0("L'identifiant ", nouvel_id, " est deja utilise."), call. = FALSE)
  }
  liste[[k]]$id <- nouvel_id
  liste
}

changer_role <- function(liste, id, role) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  if (!valider_role(role)) stop("Rôle invalide : 'admin' ou 'chef'.", call. = FALSE)
  liste[[k]]$role <- role
  liste
}

changer_perimetres <- function(liste, id, perimetres) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  liste[[k]]$perimetres <- as.character(unlist(perimetres))
  liste
}

changer_onglets <- function(liste, id, onglets) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  onglets <- as.character(unlist(onglets))
  if (!valider_onglets(onglets)) {
    stop("Onglet invalide : choisir parmi simulation, evolution, indicateurs, historique, direction.",
         call. = FALSE)
  }
  liste[[k]]$onglets <- onglets
  liste
}

changer_mot_de_passe <- function(liste, id, mdp) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  if (!nzchar(mdp)) stop("Le mot de passe est obligatoire.", call. = FALSE)
  sel <- nouveau_sel()
  liste[[k]]$sel  <- sel
  liste[[k]]$hash <- hacher_mot_de_passe(mdp, sel)
  liste
}

supprimer_utilisateur <- function(liste, id) {
  k <- position(liste, id)
  if (k == 0) stop("Utilisateur introuvable.", call. = FALSE)
  liste[[k]] <- NULL
  liste
}


## ------------------------------------------------------------------ ##
##  4. AUTHENTIFICATION                                                ##
## ------------------------------------------------------------------ ##

# Renvoie l'utilisateur si l'identifiant et le mot de passe
# correspondent, NULL sinon - jamais de message distinguant "identifiant
# inconnu" de "mot de passe faux", pour ne rien reveler de plus qu'un
# simple refus (une prudence qui coute une ligne, même si l'ensemble
# n'est pas une sécurité serieuse).
authentifier <- function(liste, id, mdp) {
  u <- trouver(liste, id)
  if (is.null(u)) return(NULL)
  if (!mot_de_passe_correct(mdp, u$sel, u$hash)) return(NULL)
  u
}


## ------------------------------------------------------------------ ##
##  5. AUTORISATIONS                                                   ##
## ------------------------------------------------------------------ ##

perimetre_autorise <- function(utilisateur, slug) {
  if (is.null(utilisateur)) return(FALSE)
  identical(utilisateur$role, "admin") || (slug %in% utilisateur$perimetres)
}

# Filtre lister_perimetres(ref) (Referentiel_V4.R) aux seuls périmètres
# autorises. Un admin voit tout, sans filtrage.
perimetres_autorises <- function(utilisateur, ref) {
  tous <- lister_perimetres(ref)
  if (is.null(utilisateur)) return(tous[0, , drop = FALSE])
  if (identical(utilisateur$role, "admin")) return(tous)
  tous[tous$slug %in% utilisateur$perimetres, , drop = FALSE]
}

# Une année est modifiable par cet utilisateur si elle n'est pas
# verrouillee, ET (l'utilisateur est admin, OU c'est la dernière année
# existante de ce périmètre). lister_annees() trie déjà par ordre
# decroissant, donc son premier element est la plus recente.
annee_modifiable_par <- function(utilisateur, slug, annee, racine = DOSSIER_DONNEES) {
  if (is.null(utilisateur)) return(FALSE)
  if (annee_verrouillee(slug, annee, racine)) return(FALSE)
  if (identical(utilisateur$role, "admin")) return(TRUE)
  toutes <- lister_annees(slug, racine)
  if (length(toutes) == 0) return(FALSE)
  identical(as.character(annee), toutes[1])
}


## ------------------------------------------------------------------ ##
##  6. PERSISTANCE, PAR VERSIONS HORODATEES                            ##
## ------------------------------------------------------------------ ##
#
#  Même principe et même raison que pour le referentiel : chaque
#  enregistrement crée un nouveau fichier horodaté à la milliseconde,
#  jamais une reecriture du même fichier. Deux administrateurs qui
#  modifient des comptes en même temps - creer un utilisateur pendant
#  qu'un autre change un mot de passe, par exemple - ne peuvent plus
#  s'ecraser l'un l'autre en silence.

chemin_versions_utilisateurs <- function(racine = DOSSIER_DONNEES) {
  file.path(racine, DOSSIER_VERSIONS_UTILISATEURS)
}

# Comme pour le referentiel et les indicateurs : un fichier relu n'est
# jamais fiable, chaque champ récupère une valeur par défaut s'il
# manque plutot que de faire planter le chargement.
.normaliser_utilisateurs <- function(x) {
  if (!is.list(x)) return(list())
  prem <- function(v, defaut) if (is.null(v) || length(v) == 0) defaut else v[[1]]
  propre <- lapply(x, function(u) {
    id <- as.character(prem(u$id, ""))
    if (!nzchar(id)) return(NULL)
    role <- as.character(prem(u$role, "chef"))
    if (!valider_role(role)) role <- "chef"
    # Un compte enregistre avant l'ajout de ce champ n'en a pas : on
    # retombe alors sur le même defaut que la creation (tout pour un
    # admin, Simulation + Evolution pour un chef), plutot que de le
    # laisser sans aucun onglet accessible.
    onglets <- as.character(unlist(u$onglets))
    if (length(onglets) == 0 || !valider_onglets(onglets)) {
      onglets <- if (identical(role, "admin")) ONGLETS_VALIDES
                 else c("simulation", "evolution")
    }
    list(id = id, nom = as.character(prem(u$nom, id)), role = role,
        sel = as.character(prem(u$sel, "")),
        hash = as.character(prem(u$hash, "")),
        perimetres = as.character(unlist(u$perimetres)),
        onglets = onglets)
  })
  Filter(Negate(is.null), propre)
}

enregistrer_utilisateurs <- function(liste, libelle = "",
                                     auteur = Sys.getenv("USERNAME"),
                                     racine = DOSSIER_DONNEES) {
  dossier <- chemin_versions_utilisateurs(racine)
  if (!dir.exists(dossier)) dir.create(dossier, recursive = TRUE)

  horodatage <- format(Sys.time(), "%Y%m%d-%H%M%OS3")
  chemin <- file.path(dossier, paste0("utilisateurs-", horodatage, ".json"))

  contenu <- list(
    horodatage   = horodatage,
    date         = format(Sys.time(), "%d/%m/%Y %H:%M:%S"),
    auteur       = if (nzchar(auteur)) auteur else "inconnu",
    libelle      = as.character(libelle),
    utilisateurs = liste
  )
  jsonlite::write_json(contenu, chemin, auto_unbox = TRUE, pretty = TRUE)
  invisible(chemin)
}

lister_versions_utilisateurs <- function(racine = DOSSIER_DONNEES) {
  vide <- data.frame(fichier = character(0), date = character(0),
                     auteur = character(0), libelle = character(0),
                     stringsAsFactors = FALSE)
  dossier <- chemin_versions_utilisateurs(racine)
  if (!dir.exists(dossier)) return(vide)

  fichiers <- list.files(dossier, pattern = "^utilisateurs-.*\\.json$",
                         full.names = TRUE)
  if (length(fichiers) == 0) return(vide)

  lignes <- lapply(fichiers, function(f) {
    x <- try(jsonlite::fromJSON(f, simplifyVector = FALSE), silent = TRUE)
    if (inherits(x, "try-error") || is.null(x$utilisateurs)) return(NULL)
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

# Relit une version precise, pour une future restauration.
charger_version_utilisateurs <- function(chemin) {
  if (!file.exists(chemin)) return(NULL)
  x <- try(jsonlite::fromJSON(chemin, simplifyVector = FALSE), silent = TRUE)
  if (inherits(x, "try-error") || is.null(x$utilisateurs)) return(NULL)
  .normaliser_utilisateurs(x$utilisateurs)
}

# La liste courante : la version la plus recente enregistree. Signature
# INCHANGEE par rapport a l'ancienne version a fichier unique.
charger_utilisateurs <- function(racine = DOSSIER_DONNEES) {
  l <- lister_versions_utilisateurs(racine)
  if (nrow(l) == 0) return(list())
  u <- charger_version_utilisateurs(l$fichier[1])
  if (is.null(u)) list() else u
}

# Detecte le tout premier demarrage : aucun compte n'existe encore.
# Sert a proposer la creation du premier administrateur plutot qu'un
# mot de passe par defaut ecrit dans le code, qui serait le genre de
# mauvaise habitude que ce module essaie justement d'eviter.
aucun_utilisateur <- function(racine = DOSSIER_DONNEES) {
  length(charger_utilisateurs(racine)) == 0
}


## ------------------------------------------------------------------ ##
##  7. AUTO-TEST                                                       ##
## ------------------------------------------------------------------ ##

tester_utilisateurs <- function() {
  tmp <- file.path(tempdir(), paste0("users-test-", as.integer(Sys.time())))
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

  cat("Hachage des mots de passe\n")
  sel <- nouveau_sel()
  h <- hacher_mot_de_passe("secret", sel)
  v("même mdp + même sel = même hash", identical(hacher_mot_de_passe("secret", sel), h))
  v("mdp different = hash different", !identical(hacher_mot_de_passe("autre", sel), h))
  v("verification correcte", mot_de_passe_correct("secret", sel, h))
  v("verification incorrecte", !mot_de_passe_correct("faux", sel, h))
  v("deux sels tires sont differents", !identical(sel, nouveau_sel()))

  cat("Creation d'utilisateurs\n")
  liste <- list()
  liste <- ajouter_utilisateur(liste, "admin1", "Alice Admin", "admin", "motdepasse1")
  liste <- ajouter_utilisateur(liste, "chef1", "Bob Chef", "chef", "motdepasse2",
                               perimetres = c("sip__lyon-nord"))
  v("2 utilisateurs", length(liste) == 2)
  refuse("identifiant en double", ajouter_utilisateur(liste, "admin1", "X", "admin", "x"))
  refuse("role invalide", ajouter_utilisateur(liste, "x", "X", "zzz", "x"))
  refuse("mot de passe vide", ajouter_utilisateur(liste, "x", "X", "admin", ""))
  refuse("identifiant invalide (espace)", ajouter_utilisateur(liste, "a b", "X", "admin", "x"))

  cat("Authentification\n")
  u <- authentifier(liste, "admin1", "motdepasse1")
  v("connexion reussie", !is.null(u) && identical(u$id, "admin1"))
  v("mauvais mot de passe refuse", is.null(authentifier(liste, "admin1", "faux")))
  v("utilisateur inconnu refuse", is.null(authentifier(liste, "zzz", "x")))
  v("le mot de passe n'est jamais stocke en clair",
    !("motdepasse1" %in% unlist(liste[[1]])))

  cat("Onglets accessibles\n")
  v("admin recoit tous les onglets par defaut",
    identical(sort(trouver(liste, "admin1")$onglets), sort(ONGLETS_VALIDES)))
  v("direction fait partie du jeu d'onglets valides", "direction" %in% ONGLETS_VALIDES)
  v("direction assignable a un chef de service",
    valider_onglets(c("evolution", "direction")))
  v("chef recoit simulation + evolution par defaut",
    identical(sort(trouver(liste, "chef1")$onglets), c("evolution", "simulation")))
  v("admin a toujours accès, quel que soit son champ onglets",
    onglet_autorise(trouver(liste, "admin1"), "historique"))
  v("chef a accès a ce qui est dans sa liste",
    onglet_autorise(trouver(liste, "chef1"), "simulation"))
  v("chef n'a pas accès a ce qui n'y est pas",
    !onglet_autorise(trouver(liste, "chef1"), "indicateurs"))
  v("NULL n'a jamais accès", !onglet_autorise(NULL, "simulation"))

  liste_avec_onglets <- ajouter_utilisateur(liste, "test_ong", "Test Onglets", "chef",
                                            "x", onglets = c("simulation", "historique"))
  v("ajouter_utilisateur transmet bien un onglets personnalise",
    identical(sort(trouver(liste_avec_onglets, "test_ong")$onglets),
              c("historique", "simulation")))

  refuse("onglet invalide a la création",
         ajouter_utilisateur(liste, "x", "X", "chef", "x", onglets = "zzz"))
  liste <- changer_onglets(liste, "chef1", c("simulation", "indicateurs"))
  v("onglets modifiés", identical(sort(trouver(liste, "chef1")$onglets),
                                  c("indicateurs", "simulation")))
  refuse("onglet invalide au changement",
         changer_onglets(liste, "chef1", "zzz"))
  refuse("changement d'onglets sur un utilisateur inconnu",
         changer_onglets(liste, "zzz", "simulation"))

  # Un compte enregistre avant l'ajout de ce champ (donc sans $onglets)
  # doit quand même recevoir un defaut cohérent a la relecture.
  ancien_format <- list(id = "vieux", nom = "Vieux Compte", role = "chef",
                        sel = "x", hash = "y")
  v("compte ancien format recoit le defaut chef",
    identical(sort(.normaliser_utilisateurs(list(ancien_format))[[1]]$onglets),
              c("evolution", "simulation")))

  cat("Modification d'un compte\n")
  liste <- renommer_utilisateur(liste, "chef1", "Bob Renomme")
  v("nom modifié", identical(trouver(liste, "chef1")$nom, "Bob Renomme"))
  liste <- changer_perimetres(liste, "chef1", c("sip__lyon-nord", "sip__lyon-sud"))
  v("périmètres modifiés", identical(trouver(liste, "chef1")$perimetres,
                                     c("sip__lyon-nord", "sip__lyon-sud")))
  ancien_hash <- trouver(liste, "chef1")$hash
  liste <- changer_mot_de_passe(liste, "chef1", "nouveaumdp")
  v("le hash change avec le mot de passe",
    !identical(trouver(liste, "chef1")$hash, ancien_hash))
  v("l'ancien mot de passe ne fonctionne plus",
    is.null(authentifier(liste, "chef1", "motdepasse2")))
  v("le nouveau mot de passe fonctionne",
    !is.null(authentifier(liste, "chef1", "nouveaumdp")))

  refuse("renommage d'un utilisateur inconnu", renommer_utilisateur(liste, "zzz", "X"))

  cat("Changer l'identifiant de connexion\n")
  refuse("identifiant déjà pris par un autre compte",
        changer_identifiant_utilisateur(liste, "chef1", "admin1"))
  refuse("nouveau format invalide (commence par un chiffre)",
        changer_identifiant_utilisateur(liste, "chef1", "1chef"))
  refuse("utilisateur inconnu", changer_identifiant_utilisateur(liste, "zzz", "nouveau"))
  v("se renommer en soi-même ne leve pas d'erreur",
    identical(changer_identifiant_utilisateur(liste, "chef1", "chef1")[[
      position(liste, "chef1")]]$id, "chef1"))

  liste_renomme <- changer_identifiant_utilisateur(liste, "chef1", "chef1bis")
  v("l'ancien identifiant n'existe plus", is.null(trouver(liste_renomme, "chef1")))
  v("le nouveau identifiant existe", !is.null(trouver(liste_renomme, "chef1bis")))
  v("le reste du compte est conservé (mot de passe notamment)",
    !is.null(authentifier(liste_renomme, "chef1bis", "nouveaumdp")) &&
      identical(trouver(liste_renomme, "chef1bis")$nom, trouver(liste, "chef1")$nom))

  liste_sans_chef <- supprimer_utilisateur(liste, "chef1")
  v("utilisateur supprime", length(liste_sans_chef) == 1)
  refuse("suppression d'un utilisateur inconnu", supprimer_utilisateur(liste, "zzz"))

  cat("Autorisations sur les perimetres\n")
  ref <- nouveau_referentiel()
  ref <- ajouter_famille(ref, "sip", "SIP")
  ref <- ajouter_service(ref, "sip", "lyon-nord", "Lyon Nord")
  ref <- ajouter_service(ref, "sip", "lyon-sud", "Lyon Sud")

  admin_u <- trouver(liste, "admin1")
  chef_u  <- trouver(liste, "chef1")   # périmètres : lyon-nord + lyon-sud

  v("admin autorise sur n'importe quel périmètre",
    perimetre_autorise(admin_u, "sip__lyon-nord") &&
      perimetre_autorise(admin_u, "sip__lyon-sud"))
  v("chef autorise sur ses périmètres",
    perimetre_autorise(chef_u, "sip__lyon-nord"))
  v("chef refuse ailleurs", !perimetre_autorise(chef_u, "sip__autre"))
  v("NULL toujours refuse", !perimetre_autorise(NULL, "sip__lyon-nord"))

  v("admin voit tous les périmètres", nrow(perimetres_autorises(admin_u, ref)) == 2)
  v("chef voit les siens", nrow(perimetres_autorises(chef_u, ref)) == 2)

  chef_restreint <- changer_perimetres(list(chef_u), "chef1", "sip__lyon-nord")[[1]]
  pc <- perimetres_autorises(chef_restreint, ref)
  v("chef restreint a un seul périmètre",
    nrow(pc) == 1 && identical(pc$slug, "sip__lyon-nord"))

  cat("Annees modifiables selon le role\n")
  slug <- slug_perimetre("sip", "lyon-nord")
  creer_annee(slug, "2024", tmp)
  creer_annee(slug, "2025", tmp)
  v("admin modifie n'importe quelle année",
    annee_modifiable_par(admin_u, slug, "2024", tmp) &&
      annee_modifiable_par(admin_u, slug, "2025", tmp))
  v("chef ne modifie que la dernière année",
    !annee_modifiable_par(chef_restreint, slug, "2024", tmp) &&
      annee_modifiable_par(chef_restreint, slug, "2025", tmp))
  verrouiller_annee(slug, "2025", "moi", tmp)
  v("année verrouillee non modifiable, même par l'admin",
    !annee_modifiable_par(admin_u, slug, "2025", tmp))
  deverrouiller_annee(slug, "2025", tmp)
  v("NULL n'a jamais le droit de modifier",
    !annee_modifiable_par(NULL, slug, "2025", tmp))

  cat("Persistance et historique des comptes\n")
  enregistrer_utilisateurs(liste, "creation initiale", "moi", tmp)
  v("aucun utilisateur dans un dossier different",
    aucun_utilisateur(file.path(tmp, "vide")))
  relu <- charger_utilisateurs(tmp)
  v("2 utilisateurs relus", length(relu) == 2)
  v("authentification apres relecture",
    !is.null(authentifier(relu, "admin1", "motdepasse1")))
  v("périmètres conservés après relecture",
    identical(trouver(relu, "chef1")$perimetres, c("sip__lyon-nord", "sip__lyon-sud")))

  Sys.sleep(0.01)
  liste_suivante <- supprimer_utilisateur(liste, "chef1")
  enregistrer_utilisateurs(liste_suivante, "suppression de chef1", "moi", tmp)
  l <- lister_versions_utilisateurs(tmp)
  v("2 versions enregistrees", nrow(l) == 2)
  v("la plus recente en premier", identical(l$libelle[1], "suppression de chef1"))
  v("l'ancienne version reste lisible",
    length(charger_version_utilisateurs(l$fichier[2])) == 2)
  v("charger_utilisateurs lit la plus recente",
    length(charger_utilisateurs(tmp)) == 1)

  v("fichier absent -> liste vide",
    length(charger_utilisateurs(file.path(tmp, "xxx"))) == 0)
  mauvais <- file.path(chemin_versions_utilisateurs(tmp),
                       "utilisateurs-99999999-999999.json")
  writeLines("pas du json", mauvais)
  v("fichier casse ignore par le listing", nrow(lister_versions_utilisateurs(tmp)) == 2)
  v("fichier casse -> NULL au chargement direct",
    is.null(charger_version_utilisateurs(mauvais)))

  unlink(tmp, recursive = TRUE)
  cat("\n", ok, " / ", total, " verifications reussies\n", sep = "")
  invisible(ok == total)
}
