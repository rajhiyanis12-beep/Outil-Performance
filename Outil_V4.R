# =====================================================================
#  Outil_V4.R  --  outil de simulation, par périmètre et par année
# ---------------------------------------------------------------------
#  Fichiers nécessaires, dans LE MÊME DOSSIER (chargés dans cet ordre) :
#      Moteur_V4.R         le calcul
#      Historique_V4.R     les versions
#      Referentiel_V4.R    l'arborescence métier
#      Directions_V4.R     les directions (étiquette posée sur des familles)
#      Annees_V4.R         le lien périmètre / année / versions
#      Import_V4.R         alimentation par collage ou fichier .ods
#      Utilisateurs_V4.R   identification, rôles, autorisations
#      Analyse_V4.R        projection, anomalies, comparaison, agrégation
#
#  Paquets :
#    install.packages(c("shiny","DT","jsonlite","plotly"))
#    install.packages("readODS")        -- pour le chargement de fichiers .ods
#    install.packages("colourpicker")   -- pour le sélecteur de couleur
#    install.packages("digest")         -- pour les mots de passe (Utilisateurs_V4.R)
#
#  Avant de lancer : Session > Set Working Directory > To Source File
#  Location. Le dossier "donnees" sera créé à côté de ce fichier.
#
#  Vérification en console après toute modification d'un module : voir
#  la séquence complète des tester_*() dans README.md, §6.
#
#  LA NAVIGATION
#      Directions -> Familles -> Services -> Sous-métiers -> Années -> Outil
#  Un service sans sous-métier mène directement aux années : c'est lui
#  la feuille de l'arbre. Un chef de service saute l'écran des
#  directions. Le fil d'Ariane en haut permet de remonter.
#
#  L'ANNEE EN COURS peut être verrouillee. Une année verrouillee reste
#  entièrement consultable, mais tous les boutons de modification
#  disparaissent et le module Années refuse l'enregistrement. Ce n'est
#  pas une sécurité - qui a accès au dossier peut retirer le fichier
#  temoin - c'est un garde-fou contre la fausse manoeuvre sur une année
#  déjà restituee.
# =====================================================================

library(shiny)
library(plotly)
library(DT)
library(jsonlite)
library(colourpicker)

source("Moteur_V4.R")
source("Historique_V4.R")
source("Referentiel_V4.R")
source("Directions_V4.R")
source("Annees_V4.R")
source("Import_V4.R")
source("Utilisateurs_V4.R")
source("Analyse_V4.R")


## =================================================================== ##
##  INTERFACE                                                          ##
## =================================================================== ##

ui <- fluidPage(
  
  tags$head(tags$style(HTML("
    body { background:#F2F4F6; }
    .container-fluid { max-width:1300px; }
    .carte { background:#FFF; border:1px solid #DCE2E7; border-radius:3px;
             padding:14px 16px; margin-bottom:14px; }
    .ind { border-bottom:1px solid #F2F4F6; padding-top:6px; }
    .ind:last-child { border-bottom:none; }
    .base { padding-top:24px; color:#4A5F70; font-size:12px;
            font-variant-numeric:tabular-nums; }
    .accueil { background:#F4F7FA; border-left:3px solid #17548C;
               padding:16px; line-height:1.6; }
    .etat-ok { background:#EFF5F1; border-left:3px solid #2C6E52;
               padding:9px 12px; }
    .etat-modif { background:#FDF3E7; border-left:3px solid #A8700F;
                  padding:9px 12px; }
    .alerte { background:#FBEEEC; border-left:3px solid #993A2B;
              padding:9px 12px; margin-bottom:12px; }
    .aide { color:#4A5F70; font-size:12.5px; }
    .formule { font-family:Consolas,monospace; font-size:13px;
               color:#17548C; background:#F4F7FA; padding:6px 9px;
               margin-top:6px; }
    .ligne-sim { background:#FFF; border:1px solid #DCE2E7; border-radius:3px;
                 padding:10px 14px; margin-bottom:12px; }
    .reglages { border-bottom:1px solid #EEF1F4; padding-bottom:8px;
                margin-bottom:10px; }
    .force { color:#A8700F; font-size:11.5px; }
    .ligne-sim .form-group { margin-bottom:4px; }
    .ligne-sim .irs { margin-top:-4px; }

    /* --- navigation --- */
    .fil { background:#152430; color:#C7D2DB; padding:9px 16px;
           margin-bottom:14px; border-radius:3px; font-size:13px; }
    .fil a { color:#8FB4D8; cursor:pointer; text-decoration:none; }
    .fil a:hover { text-decoration:underline; }
    .fil .sep { color:#5A6B7A; margin:0 8px; }
    .tuile { background:#FFF; border:1px solid #DCE2E7; border-radius:3px;
             padding:16px; margin-bottom:12px; cursor:pointer;
             transition:border-color .12s; }
    .tuile:hover { border-color:#17548C; }
    .tuile-titre { font-size:15px; font-weight:600; color:#152430; }
    .tuile-sous { font-size:12.5px; color:#4A5F70; margin-top:3px; }
    .verrou { background:#FDF3E7; border-left:3px solid #A8700F;
              padding:9px 12px; margin-bottom:12px; font-size:13px; }
    .badge-verrou { background:#A8700F; color:#FFF; font-size:11px;
                    padding:2px 7px; border-radius:2px; margin-left:8px; }
    .vide-nav { color:#7A8B99; font-style:italic; padding:14px 0; }
    .ecran-connexion { max-width:420px; margin:70px auto; }
    .barre-utilisateur { background:#152430; color:#C7D2DB; padding:8px 16px;
                         margin-bottom:0; font-size:13px; display:flex;
                         justify-content:space-between; align-items:center; }
    .barre-utilisateur a { color:#8FB4D8; cursor:pointer; margin-left:16px;
                          text-decoration:none; }
    .barre-utilisateur a:hover { text-decoration:underline; }
    /* Le champ 'Feuille' (import .ods) utilise un select natif (voir
       selectize = FALSE dans le code) pour eviter la troncature du nom
       de feuille - ceci agrandit en plus le texte lui-meme, qui restait
       petit avec la taille par defaut de Bootstrap. */
    #import_feuille { font-size:15px; height:auto; padding:8px 10px; }
    .panneau-metier { border:1px solid #D7DEE3; border-radius:6px;
                      padding:10px 14px; margin-bottom:10px; }
    .panneau-metier h5 { margin-top:0; margin-bottom:8px; color:#17548C; }
    .carte-accueil { min-height:120px; }
    .carte-accueil h4 { margin-top:0; }
    .carte-accueil h4 a { text-decoration:none; }
    .carte-accueil h4 a:hover { text-decoration:underline; }
  "))),
  
  # Le contenu entier - connexion ou application - passe par une seule
  # sortie serveur : tant que personne n'est identifie, aucune autre
  # sortie de l'application (fil d'ariane, écrans, donnees) n'est même
  # construite.
  uiOutput("corps_application")
)


## =================================================================== ##
##  SERVEUR                                                            ##
## =================================================================== ##

server <- function(input, output, session) {
  
  ## ================================================================ ##
  ##  0. IDENTIFICATION                                               ##
  ## ================================================================ ##
  #
  #  Rappel valable pour tout ce bloc : ceci IDENTIFIE, ca ne SECURISE
  #  pas. L'outil tourne sans serveur d'authentification ; quiconque a
  #  accès au poste ou au code peut contourner cet écran. Ce qu'il
  #  apporte reellement : savoir qui a fait quoi, et eviter qu'un chef
  #  de service ne modifie par erreur les indicateurs d'un autre
  #  service.
  
  session_user <- reactiveValues(u = NULL)
  login_erreur <- reactiveVal(NULL)
  # Dependance artificielle : le fichier des comptes n'est pas
  # surveille par Shiny, il faut donc un declencheur explicite apres
  # chaque ecriture (creation, suppression, changement de mot de passe).
  utilisateurs_version <- reactiveVal(0)
  
  ecran_connexion <- function(erreur = NULL) {
    div(class = "carte ecran-connexion",
        h3("Connexion"),
        if (!is.null(erreur)) div(class = "alerte", erreur),
        textInput("login_id", "Identifiant"),
        passwordInput("login_mdp", "Mot de passe"),
        actionButton("login_valider", "Se connecter", class = "btn-primary"))
  }
  
  ecran_premier_admin <- function(erreur = NULL) {
    div(class = "carte ecran-connexion",
        h3("Première configuration"),
        div(class = "aide",
            "Aucun compte n'existe encore. Créer le compte administrateur : ",
            "il pourra ensuite créer les autres comptes depuis l'écran ",
            "Utilisateurs."),
        if (!is.null(erreur)) div(class = "alerte", erreur),
        textInput("boot_id", "Identifiant"),
        textInput("boot_nom", "Nom complet"),
        passwordInput("boot_mdp", "Mot de passe"),
        passwordInput("boot_mdp2", "Confirmer le mot de passe"),
        actionButton("boot_valider", "Créer le compte administrateur",
                     class = "btn-primary"))
  }
  
  # La seule sortie de tout le fichier qui existe AVANT toute
  # identification. Tant que session_user$u est NULL, rien d'autre
  # (fil d'ariane, écrans, tableaux) n'est construit derrière.
  output$corps_application <- renderUI({
    if (is.null(session_user$u)) {
      # Le fichier des comptes ne compte QUE sur l'écran de connexion
      # (premier administrateur ou connexion normale). Une fois connecté,
      # cette dépendance reconstruisait TOUTE l'application à chaque
      # « Actualiser » : Shiny réaffichait alors le dernier rendu de
      # chaque panneau sans le recalculer, et les sélections en cours
      # (services cochés, décochés) revenaient à leur état d'origine.
      utilisateurs_version()
      if (aucun_utilisateur()) ecran_premier_admin(login_erreur())
      else ecran_connexion(login_erreur())
    } else {
      u <- session_user$u
      tagList(
        div(class = "barre-utilisateur",
            span(paste0("Connecté : ", u$nom, " (",
                        if (identical(u$role, "admin")) "administrateur" else "chef de service",
                        ")")),
            div(
              actionLink("barre_accueil", icon("home"), title = "Accueil"),
              if (identical(u$role, "admin"))
                tagList(actionLink("lien_utilisateurs", "Gestion des utilisateurs"),
                        actionLink("lien_comparaison", "Comparer les services")),
              if (onglet_autorise(u, "direction"))
                actionLink("lien_direction", "Vue Direction"),
              actionLink("actualiser_page", "Actualiser"),
              actionLink("deconnexion", "Se déconnecter"))),
        titlePanel("Pilotage de la performance"),
        uiOutput("fil_ariane"),
        uiOutput("page")
      )
    }
  })
  
  observeEvent(input$boot_valider, {
    req(aucun_utilisateur())
    id  <- trimws(input$boot_id)
    nom <- trimws(input$boot_nom)
    mdp <- input$boot_mdp
    if (!nzchar(mdp) || !identical(mdp, input$boot_mdp2)) {
      login_erreur("Les deux mots de passe doivent être identiques.")
      return()
    }
    r <- try({
      liste <- ajouter_utilisateur(list(), id, nom, "admin", mdp)
      enregistrer_utilisateurs(liste, "création du premier administrateur", id)
      liste
    }, silent = TRUE)
    if (inherits(r, "try-error")) {
      login_erreur(conditionMessage(attr(r, "condition")))
      return()
    }
    utilisateurs_version(utilisateurs_version() + 1)
    login_erreur(NULL)
    session_user$u <- authentifier(r, id, mdp)
  })
  
  observeEvent(input$login_valider, {
    id  <- trimws(input$login_id)
    mdp <- input$login_mdp
    u <- authentifier(charger_utilisateurs(), id, mdp)
    if (is.null(u)) {
      login_erreur("Identifiant ou mot de passe incorrect.")
      return()
    }
    login_erreur(NULL)
    session_user$u <- u
    
    # Un chef de service avec un seul périmètre autorise : on lui
    # evite le detour par l'accueil, direct sur ses années. Avec zero
    # ou plusieurs périmètres, il atterrit sur l'accueil, comme un
    # admin.
    if (identical(u$role, "chef")) {
      pa <- perimetres_autorises(u, nav$ref)
      if (nrow(pa) == 1) {
        nav$famille_id <- pa$famille_id[1]
        nav$service_id <- pa$service_id[1]
        nav$sous_id    <- if (nzchar(pa$sous_id[1])) pa$sous_id[1] else NULL
        nav$slug       <- pa$slug[1]
        nav$ecran      <- "annees"
        return()
      }
    }
    nav$ecran <- "accueil"
  })
  
  observeEvent(input$deconnexion, {
    session_user$u <- NULL
    nav$ecran <- "accueil"
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
  })
  
  observeEvent(input$lien_utilisateurs, {
    req(identical(session_user$u$role, "admin"))
    nav$ecran <- "utilisateurs"
  })
  
  observeEvent(input$lien_comparaison, {
    req(identical(session_user$u$role, "admin"))
    nav$ecran <- "comparaison"
  })
  
  observeEvent(input$lien_direction, {
    req(onglet_autorise(session_user$u, "direction"))
    nav$ecran <- "direction"
  })
  
  
  ## ================================================================ ##
  ##  A. ETAT DE NAVIGATION                                           ##
  ## ================================================================ ##
  
  nav <- reactiveValues(
    ecran        = "accueil",   # accueil | directions | familles | services | sous_metiers | années | outil | ...
    direction_id = NULL,
    famille_id   = NULL,
    service_id   = NULL,
    sous_id      = NULL,
    slug         = NULL,
    annee        = NULL,
    ref          = charger_referentiel(),
    directions   = charger_directions(),
    # Dependance artificielle : Shiny ne surveille pas le disque, il
    # faut donc un declencheur explicite pour relire la liste des
    # années apres une creation ou un verrouillage.
    maj_annees = 0
  )
  
  # Objets courants, ou NULL. Recalcules a chaque changement : on ne
  # stocke que les identifiants, jamais les objets eux-mêmes - sinon
  # renommer une famille laisserait une copie perimee dans l'état.
  dir_courante <- reactive({
    if (is.null(nav$direction_id) || identical(nav$direction_id, "__sans_direction__")) NULL
    else trouver(nav$directions, nav$direction_id)
  })
  fam_courante <- reactive({
    if (is.null(nav$famille_id)) NULL else trouver(nav$ref, nav$famille_id)
  })
  srv_courant <- reactive({
    f <- fam_courante()
    if (is.null(f) || is.null(nav$service_id)) NULL
    else trouver(f$services, nav$service_id)
  })
  
  # Le périmètre est verrouille pour l'année courante ?
  verrouille <- reactive({
    if (is.null(nav$slug) || is.null(nav$annee)) return(FALSE)
    annee_verrouillee(nav$slug, nav$annee)
  })
  
  # Peut-on modifier quoi que ce soit ? Pas seulement une question de
  # verrou : un chef de service ne modifie jamais une année qui n'est
  # pas la plus recente de son périmètre, même non verrouillee (voir
  # annee_modifiable_par, dans Utilisateurs_V4.R). Un admin, lui, n'est
  # arrete que par le verrou.
  modifiable <- reactive({
    if (is.null(nav$slug) || is.null(nav$annee)) return(FALSE)
    annee_modifiable_par(session_user$u, nav$slug, nav$annee)
  })
  
  aller <- function(ecran) nav$ecran <- ecran
  
  # L'auteur de toute écriture sur disque : l'identifiant de la personne
  # CONNECTÉE à l'outil. Les modules prennent par défaut
  # Sys.getenv("USERNAME"), c'est-à-dire le compte Windows qui fait
  # tourner le serveur Shiny : dès que des collègues se connectent au
  # poste qui sert de serveur, toutes leurs modifications seraient
  # signées du même nom, et l'historique ne dirait plus qui a fait quoi.
  # D'où un auteur passé explicitement à chaque appel.
  auteur_courant <- function() {
    u <- isolate(session_user$u)
    if (is.null(u) || !nzchar(u$id)) "inconnu" else u$id
  }

  # Exécute une écriture sur disque et dit si elle a réussi. En cas
  # d'échec (disque plein, droits, dossier partagé indisponible...), le
  # message est affiché au lieu d'être avalé : un enregistrement raté
  # qui passe inaperçu, c'est une modification que l'utilisateur croit
  # sauvée et qui disparaîtra à la prochaine ouverture.
  ecrire <- function(expr) {
    r <- try(expr, silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(paste("Échec de l'enregistrement :",
                             conditionMessage(attr(r, "condition"))),
                       type = "error", duration = 10)
      return(FALSE)
    }
    TRUE
  }

  # Sauvegarde du référentiel à chaque modification. On écrit D'ABORD
  # sur le disque, et on ne met l'écran à jour qu'en cas de succès :
  # dans l'ordre inverse, un échec laisserait l'écran montrer une
  # arborescence qui n'existe nulle part ailleurs.
  maj_ref <- function(nouveau) {
    if (!ecrire(enregistrer_referentiel(nouveau, auteur = auteur_courant()))) {
      return(FALSE)
    }
    nav$ref <- nouveau
    TRUE
  }

  # Même principe pour les directions.
  maj_directions <- function(nouveau) {
    if (!ecrire(enregistrer_directions(nouveau, auteur = auteur_courant()))) {
      return(FALSE)
    }
    nav$directions <- nouveau
    TRUE
  }
  
  
  ## ================================================================ ##
  ##  B. FIL D'ARIANE                                                 ##
  ## ================================================================ ##
  
  # Chaque element est un lien qui ramene a son écran. Les boutons sont
  # des actionLink pour rester discrets : un fil d'Ariane doit se lire
  # comme un chemin, pas comme une barre d'outils.
  output$fil_ariane <- renderUI({
    e <- nav$ecran
    if (identical(e, "accueil")) return(NULL)
    if (identical(e, "utilisateurs")) {
      return(div(class = "fil",
                 actionLink("fil_accueil", "Accueil"),
                 span(class = "sep", ">"), span("Gestion des utilisateurs")))
    }
    if (identical(e, "comparaison")) {
      return(div(class = "fil",
                 actionLink("fil_accueil", "Accueil"),
                 span(class = "sep", ">"), span("Comparer les services")))
    }
    if (identical(e, "direction")) {
      return(div(class = "fil",
                 actionLink("fil_accueil", "Accueil"),
                 span(class = "sep", ">"), span("Vue Direction")))
    }
    if (identical(e, "directions")) {
      return(div(class = "fil",
                 actionLink("fil_accueil", "Accueil"),
                 span(class = "sep", ">"), span("Directions")))
    }
    
    morceaux <- list(actionLink("fil_accueil", "Accueil"), span(class = "sep", ">"))
    
    # Un chef de service continue d'atteindre les familles directement -
    # ses périmètres sont déjà limités, peu importe la direction. Un
    # admin, lui, passe par l'écran des directions : le fil le montre.
    if (!is.null(nav$direction_id)) {
      label_dir <- if (identical(nav$direction_id, "__sans_direction__")) "Sans direction"
                   else {
                     d <- trouver(nav$directions, nav$direction_id)
                     if (!is.null(d)) d$nom else "Direction"
                   }
      morceaux <- c(morceaux, list(actionLink("fil_directions", "Directions"),
                                   span(class = "sep", ">"),
                                   if (identical(e, "familles")) span(label_dir)
                                   else actionLink("fil_familles", label_dir)))
    } else {
      morceaux <- c(morceaux, list(
        if (identical(e, "familles")) span("Familles de métier")
        else actionLink("fil_familles", "Familles de métier")))
    }
    
    f <- fam_courante()
    if (!is.null(f) && e %in% c("services", "sous_metiers", "annees", "outil")) {
      morceaux <- c(morceaux, list(span(class = "sep", ">"),
                                   actionLink("fil_services", f$nom)))
    }
    s <- srv_courant()
    if (!is.null(s) && e %in% c("sous_metiers", "annees", "outil")) {
      # Le service n'est cliquable que s'il a des sous-métiers :
      # sinon il n'y a pas d'écran intermédiaire ou revenir.
      a_des_sous <- !is.null(s$sous_metiers) && length(s$sous_metiers) > 0
      morceaux <- c(morceaux, list(span(class = "sep", ">"),
                                   if (a_des_sous) actionLink("fil_sous", s$nom) else span(s$nom)))
    }
    if (!is.null(nav$sous_id) && e %in% c("annees", "outil")) {
      sm <- trouver(s$sous_metiers, nav$sous_id)
      if (!is.null(sm)) {
        morceaux <- c(morceaux, list(span(class = "sep", ">"), span(sm$nom)))
      }
    }
    if (identical(e, "outil") && !is.null(nav$annee)) {
      morceaux <- c(morceaux, list(span(class = "sep", ">"),
                                   actionLink("fil_annees", nav$annee),
                                   if (verrouille()) span(class = "badge-verrou", "consultation seule")))
    }
    div(class = "fil", morceaux)
  })
  
  observeEvent(input$accueil_metiers, {
    nav$direction_id <- NULL
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
    u <- session_user$u
    if (!is.null(u) && identical(u$role, "admin")) aller("directions")
    else aller("familles")
  })
  # Deux liens mènent à l'accueil : l'icône de la barre du haut
  # (barre_accueil) et le premier élément du fil d'Ariane (fil_accueil).
  # Ils partageaient autrefois le même identifiant, donc deux éléments
  # avec le même id dans la page. Deux identifiants, deux observateurs,
  # une seule fonction - et surtout pas un observeEvent(list(...)) : une
  # liste n'est jamais NULL, et la reconstruction fréquente du fil
  # d'Ariane (son lien repart à 0) renverrait à l'accueil sans clic.
  aller_accueil <- function() {
    nav$direction_id <- NULL
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
    aller("accueil")
  }
  observeEvent(input$fil_accueil, aller_accueil())
  observeEvent(input$barre_accueil, aller_accueil())
  observeEvent(input$fil_directions, {
    nav$direction_id <- NULL
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
    aller("directions")
  })
  observeEvent(input$fil_familles, {
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
    aller("familles")
  })
  observeEvent(input$fil_services, {
    nav$service_id <- NULL; nav$sous_id <- NULL
    nav$slug <- NULL; nav$annee <- NULL
    aller("services")
  })
  observeEvent(input$fil_sous, {
    nav$sous_id <- NULL; nav$slug <- NULL; nav$annee <- NULL
    aller("sous_metiers")
  })
  observeEvent(input$fil_annees, {
    nav$annee <- NULL
    aller("annees")
  })
  
  
  ## ================================================================ ##
  ##  C. AIGUILLAGE DES ECRANS                                        ##
  ## ================================================================ ##
  
  # output$page ne depend QUE de nav$écran. Tout le contenu variable
  # passe par des uiOutput internes : sans cela, chaque modification du
  # referentiel reconstruirait la page entière, et les widgets alimentes
  # par updateCheckboxGroupInput perdraient leur contenu.
  output$page <- renderUI({
    switch(nav$ecran,
           "accueil"      = ecran_accueil(),
           "directions"   = ecran_directions(),
           "familles"     = ecran_familles(),
           "services"     = ecran_services(),
           "sous_metiers" = ecran_sous_metiers(),
           "annees"       = ecran_annees(),
           "outil"        = ecran_outil(),
           "utilisateurs" = ecran_utilisateurs(),
           "comparaison"  = ecran_comparaison(),
           "direction"    = ecran_direction(),
           div("Ecran inconnu."))
  })
  
  # Un point d'entree unique, avec une carte par destination - plutot
  # que d'atterrir directement sur l'arborescence des métiers, qui
  # n'est qu'une des choses que l'outil sait faire. Chaque carte
  # réutilise l'identifiant du lien déjà présent dans la barre du haut
  # (lien_utilisateurs, lien_comparaison, lien_direction) : un seul
  # observateur gère donc le clic, qu'il vienne d'ici ou de la barre.
  ecran_accueil <- function() {
    u <- session_user$u
    admin <- !is.null(u) && identical(u$role, "admin")
    tagList(
      div(class = "carte",
          h4("Accueil"),
          div(class = "aide", "Choisir un espace de travail.")),
      fluidRow(
        column(4, div(class = "carte carte-accueil",
                      h4(actionLink("accueil_metiers", "Familles de métier")),
                      div(class = "aide",
                          "Parcourir les métiers et leurs services pour ouvrir une ",
                          "année, simuler ou consulter son évolution."))),
        if (admin)
          column(4, div(class = "carte carte-accueil",
                        h4(actionLink("lien_comparaison", "Comparer les services")),
                        div(class = "aide",
                            "Comparer un ou plusieurs indicateurs entre tous les ",
                            "services qui les renseignent."))),
        if (onglet_autorise(u, "direction"))
          column(4, div(class = "carte carte-accueil",
                        h4(actionLink("lien_direction", "Vue Direction")),
                        div(class = "aide",
                            "Regrouper un indicateur, par somme ou par moyenne, à ",
                            "travers plusieurs services ou métiers choisis."))),
        if (admin)
          column(4, div(class = "carte carte-accueil",
                        h4(actionLink("lien_utilisateurs", "Gestion des utilisateurs")),
                        div(class = "aide",
                            "Créer, modifier ou supprimer un compte, et régler ses ",
                            "accès.")))
      )
    )
  }
  
  
  ## ---- C0. Écran des directions ----------------------------------- ##

  # Regroupe les familles par direction, sans changer nav$ref lui-même :
  # ce filtre s'applique juste avant que l'écran des familles n'affiche
  # sa liste, exactement comme le filtre déjà existant par périmètres
  # autorisés pour un chef de service - les deux se combinent sans
  # conflit.
  familles_du_contexte <- function(ref, directions, direction_id) {
    if (is.null(direction_id)) return(ref)
    if (identical(direction_id, "__sans_direction__")) {
      ids <- familles_sans_direction(directions, ref)
      return(Filter(function(f) f$id %in% ids, ref))
    }
    d <- trouver(directions, direction_id)
    if (is.null(d)) return(list())
    Filter(function(f) f$id %in% d$familles, ref)
  }

  # Regroupe des identifiants de famille par direction (+ "Sans
  # direction"), a partir d'un tableau de périmètres déjà construit
  # (lister_perimetres) - pour ne montrer que les familles qui ont
  # vraiment au moins un périmètre. Réutilisé par Vue Direction ET
  # Comparer les services : le même regroupement sert aux deux écrans.
  groupes_direction_famille <- function(directions, perims) {
    toutes_fam <- unique(perims$famille_id)
    groupes <- list()
    for (d in directions) {
      fam_ici <- intersect(d$familles, toutes_fam)
      if (length(fam_ici) > 0) groupes[[d$nom]] <- fam_ici
    }
    assignees <- unique(unlist(lapply(directions, function(d) d$familles)))
    sans_dir <- setdiff(toutes_fam, assignees)
    if (length(sans_dir) > 0) groupes[["Sans direction"]] <- sans_dir
    groupes
  }

  ecran_directions <- function() {
    admin <- !is.null(session_user$u) && identical(session_user$u$role, "admin")
    tagList(
      div(class = "carte",
          h4("Directions"),
          div(class = "aide",
              "Choisir une direction pour accéder à ses familles de métier."),
          br(),
          uiOutput("liste_directions")),
      if (admin) div(class = "carte",
                     actionButton("nav_ajout_direction", "Ajouter une direction",
                                  class = "btn-primary btn-sm"))
    )
  }

  output$liste_directions <- renderUI({
    dirs <- nav$directions
    sans_dir <- familles_sans_direction(dirs, nav$ref)
    if (length(dirs) == 0 && length(sans_dir) == 0) {
      return(div(class = "vide-nav",
                 "Aucune direction. Utiliser le bouton ci-dessous."))
    }
    tuiles <- lapply(dirs, function(d) {
      n <- length(d$familles)
      fluidRow(
        column(9, div(class = "tuile",
                      onclick = sprintf(
                        "Shiny.setInputValue('ouvrir_direction', '%s', {priority:'event'});",
                        d$id),
                      div(class = "tuile-titre", d$nom),
                      div(class = "tuile-sous",
                          paste0(n, if (n > 1) " familles" else " famille"),
                          " - code : ", d$id))),
        if (!is.null(session_user$u) && identical(session_user$u$role, "admin"))
          column(3, div(style = "padding-top:22px;",
                       tags$button(class = "btn btn-default btn-sm", type = "button",
                                   onclick = sprintf(
                                     "Shiny.setInputValue('modifier_direction','%s',{priority:'event'});",
                                     d$id), "Renommer"),
                       tags$button(class = "btn btn-default btn-sm", type = "button",
                                   onclick = sprintf(
                                     "Shiny.setInputValue('supprimer_direction','%s',{priority:'event'});",
                                     d$id), "Supprimer")))
      )
    })
    # La tuile "Sans direction" ne s'affiche que si elle contient
    # vraiment quelque chose : sinon, une fois toutes les familles
    # rangées, elle resterait à vie comme une case vide sans intérêt.
    if (length(sans_dir) > 0) {
      tuiles <- c(tuiles, list(fluidRow(column(12, div(
        class = "tuile", style = "border-style:dashed;",
        onclick = "Shiny.setInputValue('ouvrir_direction', '__sans_direction__', {priority:'event'});",
        div(class = "tuile-titre", "Sans direction"),
        div(class = "tuile-sous",
            paste0(length(sans_dir),
                  if (length(sans_dir) > 1) " familles non rangées" else " famille non rangée")))))))
    }
    tagList(tuiles)
  })

  observeEvent(input$ouvrir_direction, {
    nav$direction_id <- input$ouvrir_direction
    nav$famille_id <- NULL; nav$service_id <- NULL; nav$sous_id <- NULL
    aller("familles")
  })

  # Reassigner une famille EXISTANTE a une direction differente - la
  # seule facon de ranger les familles creees avant l'arrivee de cette
  # fonctionnalite, ou de corriger un classement.
  reassignation <- reactiveValues(famille_id = NULL)

  observeEvent(input$changer_direction_famille, {
    f <- trouver(nav$ref, input$changer_direction_famille)
    if (is.null(f)) return()
    reassignation$famille_id <- f$id
    actuelle <- direction_de_famille(nav$directions, f$id)
    choix <- c("Sans direction" = "__sans_direction__",
              stats::setNames(vapply(nav$directions, function(d) d$id, character(1)),
                             vapply(nav$directions, function(d) d$nom, character(1))))
    showModal(modalDialog(
      title = paste("Direction de", f$nom), size = "s", easyClose = FALSE,
      selectInput("frm_direction_famille", NULL, choices = choix,
                 selected = if (is.na(actuelle)) "__sans_direction__" else actuelle),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_direction_famille", "Enregistrer",
                                    class = "btn-primary"))))
  })

  observeEvent(input$conf_direction_famille, {
    fid <- reassignation$famille_id
    if (is.null(fid)) { removeModal(); return() }
    choisi <- input$frm_direction_famille
    ok <- if (identical(choisi, "__sans_direction__")) {
      appliquer(retirer_famille(nav$directions, fid), maj_directions)
    } else {
      appliquer(assigner_famille(nav$directions, choisi, fid), maj_directions)
    }
    if (isTRUE(ok)) {
      reassignation$famille_id <- NULL
      removeModal()
    }
  })


  ## ---- C1. Écran des familles ----------------------------------- ##
  
  ecran_familles <- function() {
    admin <- !is.null(session_user$u) && identical(session_user$u$role, "admin")
    tagList(
      div(class = "carte",
          h4("Familles de métier"),
          div(class = "aide",
              "Choisir une famille pour accéder à ses services."),
          br(),
          uiOutput("liste_familles")),
      if (admin) div(class = "carte",
                     actionButton("nav_ajout_famille", "Ajouter une famille",
                                  class = "btn-primary btn-sm"))
    )
  }
  
  output$liste_familles <- renderUI({
    ref <- familles_du_contexte(nav$ref, nav$directions, nav$direction_id)
    u <- session_user$u
    chef <- !is.null(u) && identical(u$role, "chef")
    if (chef) {
      ids_ok <- unique(perimetres_autorises(u, ref)$famille_id)
      ref <- Filter(function(f) f$id %in% ids_ok, ref)
    }
    if (length(ref) == 0) {
      msg <- if (chef) "Aucun périmètre ne t'a été attribué. Contacter un administrateur."
      else "Aucune famille de métier. Utiliser le bouton ci-dessous."
      return(div(class = "vide-nav", msg))
    }
    # Pour un chef, le compteur ne doit annoncer que les services qu'il
    # verra en ouvrant la famille - pas le total, qui promettait « 3
    # services » pour n'en montrer qu'un.
    pa_chef <- if (chef) perimetres_autorises(u, nav$ref) else NULL
    tagList(lapply(ref, function(f) {
      n <- if (chef) length(unique(pa_chef$service_id[pa_chef$famille_id == f$id]))
           else length(f$services)
      fluidRow(
        column(9, div(class = "tuile",
                      onclick = sprintf(
                        "Shiny.setInputValue('ouvrir_famille', '%s', {priority:'event'});",
                        f$id),
                      div(class = "tuile-titre", f$nom),
                      div(class = "tuile-sous",
                          paste0(n, if (n > 1) " services" else " service"),
                          " - code : ", f$id))),
        # Boutons en JavaScript pur : ils ecrivent tous dans le MEME
        # input, avec l'identifiant en valeur. Un seul observateur
        # suffit alors côté serveur, au lieu d'un par famille - et on
        # evite de creer des observateurs dans une boucle.
        if (!chef) column(3, div(style = "padding-top:22px;",
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('modifier_famille','%s',{priority:'event'});",
                                               f$id), "Renommer"),
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('supprimer_famille','%s',{priority:'event'});",
                                               f$id), "Supprimer"),
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('changer_direction_famille','%s',{priority:'event'});",
                                               f$id), "Direction")))
      )
    }))
  })
  
  observeEvent(input$ouvrir_famille, {
    nav$famille_id <- input$ouvrir_famille
    nav$service_id <- NULL; nav$sous_id <- NULL
    aller("services")
  })
  
  
  ## ---- C2. Écran des services ----------------------------------- ##
  
  ecran_services <- function() {
    admin <- !is.null(session_user$u) && identical(session_user$u$role, "admin")
    tagList(
      div(class = "carte",
          h4(textOutput("titre_services", inline = TRUE)),
          # Une explication sur la structure de l'arborescence : utile à
          # qui peut la modifier, du bruit pour un chef de service.
          if (admin)
            div(class = "aide",
                "Un service sans sous-métier porte directement les données. ",
                "Dès qu'il reçoit un sous-métier, il devient un conteneur et ",
                "ce sont ses sous-métiers qui portent les données."),
          br(),
          uiOutput("liste_services")),
      if (admin) div(class = "carte",
                     actionButton("nav_ajout_service", "Ajouter un service",
                                  class = "btn-primary btn-sm"))
    )
  }
  
  output$titre_services <- renderText({
    f <- fam_courante()
    if (is.null(f)) "Services" else paste("Services de", f$nom)
  })
  
  output$liste_services <- renderUI({
    f <- fam_courante()
    if (is.null(f)) return(div(class = "vide-nav", "Famille introuvable."))
    u <- session_user$u
    chef <- !is.null(u) && identical(u$role, "chef")
    services <- f$services
    if (chef) {
      pa <- perimetres_autorises(u, nav$ref)
      ids_ok <- unique(pa$service_id[pa$famille_id == f$id])
      services <- Filter(function(s) s$id %in% ids_ok, services)
    }
    if (length(services) == 0) {
      msg <- if (chef) "Aucun service accessible dans cette famille."
      else "Aucun service dans cette famille."
      return(div(class = "vide-nav", msg))
    }
    tagList(lapply(services, function(s) {
      n <- length(s$sous_metiers)
      sous <- if (n == 0) "porte les données"
      else paste0(n, if (n > 1) " sous-métiers" else " sous-métier")
      fluidRow(
        column(9, div(class = "tuile",
                      onclick = sprintf(
                        "Shiny.setInputValue('ouvrir_service', '%s', {priority:'event'});",
                        s$id),
                      div(class = "tuile-titre", s$nom),
                      div(class = "tuile-sous", sous, " - code : ", s$id))),
        if (!chef) column(3, div(style = "padding-top:22px;",
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('modifier_service','%s',{priority:'event'});",
                                               s$id), "Renommer"),
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('supprimer_service','%s',{priority:'event'});",
                                               s$id), "Supprimer")))
      )
    }))
  })
  
  observeEvent(input$ouvrir_service, {
    nav$service_id <- input$ouvrir_service
    nav$sous_id <- NULL
    s <- srv_courant()
    # Aiguillage : un service sans sous-métier est lui-même le
    # périmètre, on saute donc l'écran intermédiaire.
    if (!is.null(s) && length(s$sous_metiers) > 0) {
      aller("sous_metiers")
    } else {
      nav$slug <- slug_perimetre(nav$famille_id, nav$service_id, NULL)
      aller("annees")
    }
  })
  
  
  ## ---- C3. Écran des sous-métiers ------------------------------- ##
  
  ecran_sous_metiers <- function() {
    admin <- !is.null(session_user$u) && identical(session_user$u$role, "admin")
    tagList(
      div(class = "carte",
          h4(textOutput("titre_sous", inline = TRUE)),
          br(),
          uiOutput("liste_sous")),
      if (admin) div(class = "carte",
                     actionButton("nav_ajout_sous", "Ajouter un sous-métier",
                                  class = "btn-primary btn-sm"))
    )
  }
  
  output$titre_sous <- renderText({
    s <- srv_courant()
    if (is.null(s)) "Sous-métiers" else paste("Sous-métiers de", s$nom)
  })
  
  output$liste_sous <- renderUI({
    s <- srv_courant()
    if (is.null(s)) return(div(class = "vide-nav", "Service introuvable."))
    u <- session_user$u
    chef <- !is.null(u) && identical(u$role, "chef")
    sms <- s$sous_metiers
    if (chef) {
      pa <- perimetres_autorises(u, nav$ref)
      ids_ok <- unique(pa$sous_id[pa$famille_id == nav$famille_id &
                                    pa$service_id == s$id])
      sms <- Filter(function(m) m$id %in% ids_ok, sms)
    }
    if (length(sms) == 0) {
      msg <- if (chef) "Aucun sous-métier accessible dans ce service."
      else "Aucun sous-métier dans ce service."
      return(div(class = "vide-nav", msg))
    }
    tagList(lapply(sms, function(m) {
      fluidRow(
        column(9, div(class = "tuile",
                      onclick = sprintf(
                        "Shiny.setInputValue('ouvrir_sous', '%s', {priority:'event'});",
                        m$id),
                      div(class = "tuile-titre", m$nom),
                      div(class = "tuile-sous", "code : ", m$id))),
        if (!chef) column(3, div(style = "padding-top:22px;",
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('modifier_sous','%s',{priority:'event'});",
                                               m$id), "Renommer"),
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('supprimer_sous','%s',{priority:'event'});",
                                               m$id), "Supprimer")))
      )
    }))
  })
  
  observeEvent(input$ouvrir_sous, {
    nav$sous_id <- input$ouvrir_sous
    nav$slug <- slug_perimetre(nav$famille_id, nav$service_id, nav$sous_id)
    aller("annees")
  })
  
  
  ## ---- C4. Écran des années ------------------------------------- ##
  
  ecran_annees <- function() {
    admin <- !is.null(session_user$u) && identical(session_user$u$role, "admin")
    tagList(
      div(class = "carte",
          h4("Années"),
          div(class = "aide",
              "Choisir une année pour ouvrir l'outil de simulation. ",
              "Une année verrouillée reste consultable mais ne peut plus ",
              "être modifiée."),
          br(),
          uiOutput("liste_annees")),
      if (admin) div(class = "carte",
                     h4("Ouvrir une nouvelle année"),
                     fluidRow(
                       column(3, numericInput("nouvelle_annee", "Année",
                                              value = as.integer(format(Sys.Date(), "%Y")),
                                              min = 2000, max = 2100, step = 1)),
                       column(5, uiOutput("choix_reprise")),
                       column(4, div(style = "padding-top:24px;",
                                     actionButton("btn_creer_annee", "Créer",
                                                  class = "btn-primary btn-sm")))
                     ),
                     div(class = "aide",
                         "Reprendre une année existante recopie ses indicateurs et ",
                         "leurs valeurs de base : il ne reste qu'à actualiser les ",
                         "chiffres, au lieu de tout ressaisir.")),
      if (onglet_autorise(session_user$u, "evolution"))
        tagList(
          div(class = "carte",
              h4("Évolution pluriannuelle"),
              div(class = "aide",
                  "Une seule vue pour tout le service, qui reprend TOUTES les ",
                  "années enregistrées - inutile d'ouvrir une année précise pour ",
                  "la consulter, et elle se met à jour au fur et à mesure que de ",
                  "nouvelles années s'ajoutent. Les courbes reprennent les ",
                  "VALEURS DE BASE, jamais les valeurs simulées.",
                  # Seulement pour qui a accès à l'onglet en question : à un
                  # chef qui ne le voit pas, cette consigne serait inapplicable.
                  if (onglet_autorise(session_user$u, "indicateurs"))
                    paste0(" Les indicateurs affichés ici se choisissent en cochant ",
                           "la case « Évolution » dans le tableau de l'onglet ",
                           "Indicateurs et calculs d'une année."))),
          uiOutput("zone_evolution"),
          # Construit ici, une seule fois avec l'écran, et non dans un
          # renderUI : le seuil saisi ne se réinitialise donc pas à chaque
          # recalcul du tableau.
          div(class = "carte",
              h4("Variations inhabituelles"),
              div(class = "aide",
                  "Tous les indicateurs du service, cochés « Évolution » ou non : ",
                  "une variation d'une année sur l'autre qui dépasse le seuil ",
                  "ci-dessous est signalée, sur la période choisie plus haut. ",
                  "La dernière colonne apporte un second avis : la valeur est-elle ",
                  "aussi hors norme par rapport à toute la série ? Une tendance ",
                  "régulière franchit le seuil chaque année sans être hors norme ; ",
                  "ce second avis n'est calculé qu'à partir de 4 années. Sur la ",
                  "courbe d'évolution, les points signalés sont entourés de rouge."),
              fluidRow(column(3, numericInput("ano_seuil", "Seuil de variation (%)",
                                              value = 30, min = 1, max = 1000, step = 5))),
              DT::DTOutput("tbl_anomalies"))
        )
    )
  }
  
  output$choix_reprise <- renderUI({
    req(nav$slug)
    a <- annees_renseignees(nav$slug)
    ch <- c("Partir d'une page blanche" = "")
    if (length(a) > 0) ch <- c(ch, stats::setNames(a, paste("Reprendre", a)))
    selectInput("annee_source", "Point de départ", choices = ch, width = "100%")
  })
  
  output$liste_annees <- renderUI({
    req(nav$slug)
    nav$maj_annees   # dependance artificielle : le disque n'est pas surveille
    u <- session_user$u
    admin <- !is.null(u) && identical(u$role, "admin")
    a <- lister_annees(nav$slug)
    if (length(a) == 0) {
      return(div(class = "vide-nav",
                 "Aucune année ouverte pour ce périmètre."))
    }
    tagList(lapply(a, function(an) {
      cfg <- config_annee(nav$slug, an)
      n <- if (is.null(cfg)) 0 else length(cfg)
      verr <- annee_verrouillee(nav$slug, an)
      fluidRow(
        column(9, div(class = "tuile",
                      onclick = sprintf(
                        "Shiny.setInputValue('ouvrir_annee', '%s', {priority:'event'});",
                        an),
                      div(class = "tuile-titre", an,
                          if (verr) span(class = "badge-verrou", "verrouillée")),
                      div(class = "tuile-sous",
                          if (n == 0) "aucun indicateur"
                          else paste0(n, if (n > 1) " indicateurs" else " indicateur")))),
        if (admin) column(3, div(style = "padding-top:22px;",
                                 tags$button(class = "btn btn-default btn-sm", type = "button",
                                             onclick = sprintf(
                                               "Shiny.setInputValue('%s','%s',{priority:'event'});",
                                               if (verr) "deverrouiller" else "verrouiller", an),
                                             if (verr) "Déverrouiller" else "Verrouiller"),
                                 if (!verr) tagList(
                                   tags$button(class = "btn btn-default btn-sm", type = "button",
                                               onclick = sprintf(
                                                 "Shiny.setInputValue('renommer_annee_id','%s',{priority:'event'});",
                                                 an),
                                               "Renommer"),
                                   tags$button(class = "btn btn-default btn-sm", type = "button",
                                               onclick = sprintf(
                                                 "Shiny.setInputValue('supprimer_annee_id','%s',{priority:'event'});",
                                                 an),
                                               "Supprimer"))))
      )
    }))
  })
  
  observeEvent(input$ouvrir_annee, {
    nav$annee <- input$ouvrir_annee
    aller("outil")
  })
  
  
  ## ================================================================ ##
  ##  D. MODIFICATION DE L'ARBORESCENCE                               ##
  ## ================================================================ ##
  
  # Les fonctions du module Referentiel s'arretent avec un message
  # explicite en cas de refus. On les entoure d'un try() et on relaie le
  # message : la règle vit dans le module, l'interface ne fait que
  # l'afficher. Une règle qui ne vit que dans l'interface finit par être
  # contournee.
  appliquer <- function(expr, maj_fn = maj_ref) {
    r <- try(expr, silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")),
                       type = "error", duration = 8)
      return(FALSE)
    }
    # FALSE si l'écriture sur disque a échoué : le formulaire reste alors
    # ouvert, plutôt que de se fermer comme si tout s'était bien passé.
    isTRUE(maj_fn(r))
  }
  
  # Ce que le formulaire est en train de creer ou de modifier.
  edition <- reactiveValues(niveau = NULL, id = NULL, code_touche = FALSE)
  
  formulaire_niveau <- function(titre, nom_valeur = "", id_existant = NULL) {
    modification <- !is.null(id_existant)
    modalDialog(
      title = titre, size = "m", easyClose = FALSE,
      textInput("frm_niv_nom", "Libellé", value = nom_valeur),
      if (modification)
        div(class = "aide", paste("Code :", id_existant, "(non modifiable)"))
      else
        tagList(
          textInput("frm_niv_id", "Code (minuscules, chiffres et tirets)", ""),
          div(class = "aide",
              "Le code sert de nom de dossier sur le disque. Il ne pourra ",
              "plus être changé ensuite : le libellé, lui, reste modifiable ",
              "à tout moment. C'est la même séparation que pour les ",
              "indicateurs - le code sert à la machine, le libellé à ",
              "l'humain.")),
      footer = tagList(modalButton("Annuler"),
                       actionButton("frm_niv_valider", "Enregistrer",
                                    class = "btn-primary")))
  }
  
  ouvrir_formulaire <- function(niveau, id = NULL, nom = "") {
    edition$niveau <- niveau
    edition$id <- id
    edition$code_touche <- FALSE
    libelles <- c(direction = "une direction",
                  famille = "une famille de métier",
                  service = "un service",
                  sous    = "un sous-métier")
    titre <- if (is.null(id)) paste("Ajouter", libelles[[niveau]])
    else paste("Renommer :", nom)
    showModal(formulaire_niveau(titre, nom, id))
  }
  
  # Le code se remplit tout seul pendant la frappe du libellé, tant que
  # l'utilisateur ne l'a pas edite lui-même.
  observeEvent(input$frm_niv_nom, {
    if (isTRUE(edition$code_touche)) return()
    if (!is.null(edition$id)) return()      # en modification, pas de code
    updateTextInput(session, "frm_niv_id", value = slugifier(input$frm_niv_nom))
  }, ignoreInit = TRUE)
  
  observeEvent(input$frm_niv_id, {
    auto <- slugifier(isolate(input$frm_niv_nom))
    if (!identical(input$frm_niv_id, auto)) edition$code_touche <- TRUE
  }, ignoreInit = TRUE)
  
  observeEvent(input$nav_ajout_direction, ouvrir_formulaire("direction"))
  observeEvent(input$nav_ajout_famille, ouvrir_formulaire("famille"))
  observeEvent(input$nav_ajout_service, ouvrir_formulaire("service"))
  observeEvent(input$nav_ajout_sous,    ouvrir_formulaire("sous"))
  
  # Un observateur par ACTION, pas par element : les boutons de la liste
  # ecrivent tous dans le même input, avec l'identifiant en valeur.
  # C'est le même principe que l'observateur unique des curseurs - ne
  # jamais creer un observeEvent par element dans une boucle.
  observeEvent(input$modifier_direction, {
    d <- trouver(nav$directions, input$modifier_direction)
    if (!is.null(d)) ouvrir_formulaire("direction", d$id, d$nom)
  })
  observeEvent(input$modifier_famille, {
    f <- trouver(nav$ref, input$modifier_famille)
    if (!is.null(f)) ouvrir_formulaire("famille", f$id, f$nom)
  })
  observeEvent(input$modifier_service, {
    f <- fam_courante()
    if (is.null(f)) return()
    s <- trouver(f$services, input$modifier_service)
    if (!is.null(s)) ouvrir_formulaire("service", s$id, s$nom)
  })
  observeEvent(input$modifier_sous, {
    s <- srv_courant()
    if (is.null(s)) return()
    m <- trouver(s$sous_metiers, input$modifier_sous)
    if (!is.null(m)) ouvrir_formulaire("sous", m$id, m$nom)
  })
  
  observeEvent(input$frm_niv_valider, {
    # Garde-fou du bouton modal : son compteur repart de zero a chaque
    # ouverture, ce que Shiny voit comme un changement.
    if (is.null(input$frm_niv_valider) || input$frm_niv_valider < 1) return()
    
    niv <- edition$niveau
    if (is.null(niv)) { removeModal(); return() }
    nom <- trimws(as.character(input$frm_niv_nom))
    
    if (is.null(edition$id)) {
      id <- trimws(as.character(input$frm_niv_id))
      
      # Avant d'ajouter un sous-métier, prévenir si le service porte
      # déjà des données : il va devenir un conteneur et ces données
      # cesseront d'être accessibles depuis l'interface.
      if (identical(niv, "sous")) {
        msg <- avertissement_sous_metier(nav$ref, nav$famille_id, nav$service_id)
        if (nzchar(msg)) showNotification(msg, type = "warning", duration = 12)
      }
      
      ok <- switch(niv,
                   "direction" = appliquer(ajouter_direction(nav$directions, id, nom),
                                          maj_directions),
                   "famille" = {
                     ok_f <- appliquer(ajouter_famille(nav$ref, id, nom))
                     # Une famille créée depuis une direction lui appartient
                     # directement : sans ça, elle apparaîtrait "sans
                     # direction" alors que le contexte était pourtant
                     # clair au moment de la créer.
                     if (isTRUE(ok_f) && !is.null(nav$direction_id) &&
                         !identical(nav$direction_id, "__sans_direction__")) {
                       appliquer(assigner_famille(nav$directions, nav$direction_id, id),
                                maj_directions)
                     }
                     ok_f
                   },
                   "service" = appliquer(ajouter_service(nav$ref, nav$famille_id, id, nom)),
                   "sous"    = appliquer(ajouter_sous_metier(nav$ref, nav$famille_id,
                                                             nav$service_id, id, nom)),
                   FALSE)
    } else {
      ok <- switch(niv,
                   "direction" = appliquer(renommer_direction(nav$directions, edition$id, nom),
                                          maj_directions),
                   "famille" = appliquer(renommer_famille(nav$ref, edition$id, nom)),
                   "service" = appliquer(renommer_service(nav$ref, nav$famille_id,
                                                          edition$id, nom)),
                   "sous"    = appliquer(renommer_sous_metier(nav$ref, nav$famille_id,
                                                              nav$service_id,
                                                              edition$id, nom)),
                   FALSE)
    }
    
    if (isTRUE(ok)) {
      edition$niveau <- NULL
      edition$id <- NULL
      removeModal()
    }
  })
  
  # --- Suppressions, avec confirmation ----------------------------- #
  
  suppression <- reactiveValues(niveau = NULL, id = NULL)
  
  demander_suppression <- function(niveau, id, nom) {
    suppression$niveau <- niveau
    suppression$id <- id
    titre_action <- if (identical(niveau, "direction"))
      paste0("Supprimer la direction ", nom, " ?")
      else paste0("Supprimer ", nom, " de l'arborescence ?")
    aide <- if (identical(niveau, "direction"))
      tagList("Les familles qu'elle regroupait ne sont pas supprimées : elles ",
             "redeviennent simplement sans direction, comme avant la création ",
             "de celle-ci.")
      else tagList("Les données déjà saisies restent sur le disque : seule l'entrée ",
                  "de l'arborescence disparaît. Recréer le même code les rendra de ",
                  "nouveau accessibles. Une arborescence se corrige, des chiffres ",
                  "déjà restitués ne se détruisent pas d'un clic.")
    showModal(modalDialog(
      title = "Confirmer la suppression",
      p(titre_action),
      div(class = "aide", aide),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_suppression", "Supprimer",
                                    class = "btn-danger")),
      easyClose = TRUE))
  }
  
  observeEvent(input$supprimer_direction, {
    d <- trouver(nav$directions, input$supprimer_direction)
    if (!is.null(d)) demander_suppression("direction", d$id, d$nom)
  })
  observeEvent(input$supprimer_famille, {
    f <- trouver(nav$ref, input$supprimer_famille)
    if (!is.null(f)) demander_suppression("famille", f$id, f$nom)
  })
  observeEvent(input$supprimer_service, {
    f <- fam_courante()
    if (is.null(f)) return()
    s <- trouver(f$services, input$supprimer_service)
    if (!is.null(s)) demander_suppression("service", s$id, s$nom)
  })
  observeEvent(input$supprimer_sous, {
    s <- srv_courant()
    if (is.null(s)) return()
    m <- trouver(s$sous_metiers, input$supprimer_sous)
    if (!is.null(m)) demander_suppression("sous", m$id, m$nom)
  })
  
  observeEvent(input$conf_suppression, {
    if (is.null(input$conf_suppression) || input$conf_suppression < 1) return()
    niv <- suppression$niveau
    if (is.null(niv)) { removeModal(); return() }
    ok <- switch(niv,
                 "direction" = appliquer(supprimer_direction(nav$directions, suppression$id),
                                        maj_directions),
                 "famille" = appliquer(supprimer_famille(nav$ref, suppression$id)),
                 "service" = appliquer(supprimer_service(nav$ref, nav$famille_id,
                                                         suppression$id)),
                 "sous"    = appliquer(supprimer_sous_metier(nav$ref, nav$famille_id,
                                                             nav$service_id,
                                                             suppression$id)),
                 FALSE)
    if (isTRUE(ok)) {
      suppression$niveau <- NULL
      removeModal()
    }
  })
  
  
  ## ================================================================ ##
  ##  E. CREATION ET VERROUILLAGE DES ANNEES                          ##
  ## ================================================================ ##
  
  observeEvent(input$btn_creer_annee, {
    req(nav$slug)
    an <- input$nouvelle_annee
    if (is.null(an) || !is.finite(an)) {
      showNotification("Année invalide.", type = "error"); return()
    }
    an <- as.character(as.integer(an))
    src <- input$annee_source
    
    r <- try({
      if (!is.null(src) && nzchar(src)) {
        # Reprendre le parametrage de l'année précédente : sans cela,
        # il faudrait resaisir tous les indicateurs chaque janvier.
        reprendre_annee(nav$slug, src, an, auteur = auteur_courant())
      } else {
        if (!creer_annee(nav$slug, an)) {
          stop("Cette année existe déjà.", call. = FALSE)
        }
      }
    }, silent = TRUE)
    
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")),
                       type = "error", duration = 8)
      return()
    }
    nav$maj_annees <- nav$maj_annees + 1
    showNotification(paste("Année", an, "ouverte."), type = "message")
  })
  
  observeEvent(input$verrouiller, {
    req(nav$slug)
    ecrire(verrouiller_annee(nav$slug, input$verrouiller, auteur = auteur_courant()))
    nav$maj_annees <- nav$maj_annees + 1
  })

  observeEvent(input$deverrouiller, {
    req(nav$slug)
    ecrire(deverrouiller_annee(nav$slug, input$deverrouiller))
    nav$maj_annees <- nav$maj_annees + 1
  })
  
  observeEvent(input$renommer_annee_id, {
    an <- input$renommer_annee_id
    showModal(modalDialog(
      title = paste("Renommer l'année", an),
      numericInput("nouvelle_annee_nom", "Nouveau millésime",
                   value = as.integer(an), min = 2000, max = 2100, step = 1),
      div(class = "aide",
          "Les versions déjà enregistrées sont conservées, seul le ",
          "millésime change."),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_renommer_annee", "Renommer",
                                    class = "btn-primary")),
      easyClose = TRUE))
  })
  
  observeEvent(input$conf_renommer_annee, {
    if (is.null(input$conf_renommer_annee) || input$conf_renommer_annee < 1) return()
    req(nav$slug)
    an <- input$renommer_annee_id
    nouv <- input$nouvelle_annee_nom
    if (is.null(nouv) || !is.finite(nouv)) {
      showNotification("Millésime invalide.", type = "error"); return()
    }
    r <- try(renommer_annee(nav$slug, an, as.character(as.integer(nouv))),
             silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")),
                       type = "error", duration = 8)
      return()
    }
    nav$maj_annees <- nav$maj_annees + 1
    removeModal()
  })
  
  observeEvent(input$supprimer_annee_id, {
    an <- input$supprimer_annee_id
    showModal(modalDialog(
      title = "Confirmer la suppression",
      p(strong(paste0("Supprimer définitivement l'année ", an, " ?"))),
      div(class = "alerte",
          "Contrairement à la suppression d'un service ou d'une famille, ",
          "cette action EFFACE toutes les versions enregistrées pour cette ",
          "année. Il n'y a pas de retour en arrière possible."),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_supprimer_annee", "Supprimer définitivement",
                                    class = "btn-danger")),
      easyClose = TRUE))
  })
  
  observeEvent(input$conf_supprimer_annee, {
    if (is.null(input$conf_supprimer_annee) || input$conf_supprimer_annee < 1) return()
    req(nav$slug)
    an <- input$supprimer_annee_id
    r <- try(supprimer_annee(nav$slug, an), silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")),
                       type = "error", duration = 8)
      return()
    }
    nav$maj_annees <- nav$maj_annees + 1
    removeModal()
  })
  
  
  ## ================================================================ ##
  ##  F. L'OUTIL : COQUILLE DE L'ECRAN                                ##
  ## ================================================================ ##
  
  # Comme output$page, cette coquille ne depend que de nav$écran : tout
  # le contenu variable passe par des uiOutput internes. Sans cela,
  # chaque modification du parametrage reconstruirait l'écran entier, et
  # le checkboxGroupInput alimente par updateCheckboxGroupInput perdrait
  # ses cases - c'est le piege qui vidait l'onglet Simulation apres
  # chaque ajout d'indicateur.
  # L'ordre des onglets, tel qu'il apparait a l'écran : Simulation,
  # Indicateurs et calculs, Historique. L'evolution n'est plus ici :
  # elle vit desormais au niveau du périmètre, sur l'écran des années
  # (une seule vue par service, qui n'a pas besoin qu'une année precise
  # soit ouverte pour être consultee).
  #
  # QUI VOIT QUOI n'est pas fige sur le role : chaque compte porte son
  # propre champ "onglets" (Utilisateurs_V4.R), modifiable librement
  # depuis l'écran Utilisateurs. Un admin voit toujours tout, quoi que
  # contienne ce champ pour lui - onglet_autorise() le garantit. Un
  # chef de service ne voit que ceux presents dans sa liste.
  ecran_outil <- function() {
    u <- session_user$u
    
    tab_simulation <- tabPanel("Simulation", br(),
                               uiOutput("alerte_config"),
                               uiOutput("bandeau_simulation"),
                               fluidRow(
                                 column(4, uiOutput("zone_curseurs_auto")),
                                 column(8, uiOutput("lignes_simulation"))
                               ),
                               uiOutput("carte_resoudre"))
    
    tab_indicateurs <- tabPanel("Indicateurs et calculs", br(),
                                div(class = "carte",
                                    DT::DTOutput("tbl_indicateurs"),
                                    br(),
                                    uiOutput("boutons_indicateurs")),
                                uiOutput("carte_import_base"),
                                uiOutput("carte_import_apercu"))
    
    tab_historique <- tabPanel("Historique", br(),
                               div(class = "carte",
                                   uiOutput("etat_sauvegarde"),
                                   br(),
                                   uiOutput("boutons_historique")),
                               div(class = "carte",
                                   h4("Versions enregistrées"),
                                   div(class = "aide",
                                       "Sélectionner une ligne pour la restaurer. Restaurer ne ",
                                       "détruit rien : la version restaurée est enregistrée ",
                                       "comme une nouvelle entrée."),
                                   br(),
                                   DT::DTOutput("tbl_versions")))
    
    disponibles <- list(simulation = tab_simulation,
                        indicateurs = tab_indicateurs, historique = tab_historique)
    autorises <- Filter(function(code) onglet_autorise(u, code), names(disponibles))
    onglets <- disponibles[autorises]
    
    if (length(onglets) == 0) {
      return(div(class = "carte aide",
                 "Aucun onglet ne t'est accessible ici. Contacte un administrateur."))
    }
    
    tagList(
      uiOutput("bandeau_verrou"),
      uiOutput("bandeau_modifs"),
      do.call(tabsetPanel, c(list(id = "onglets"), unname(onglets))),
      br()
    )
  }

  # Le même avertissement que dans l'onglet Historique, mais visible au
  # dessus de TOUS les onglets : cocher une case du tableau ou modifier
  # un indicateur se fait ailleurs que dans l'Historique, et l'on pouvait
  # quitter l'année sans jamais voir que rien n'avait été enregistré.
  # Réservé à qui peut enregistrer (onglet Historique accessible) : un
  # chef de service qui change une couleur ne peut rien y faire.
  output$bandeau_modifs <- renderUI({
    if (!modifiable() || !modifie()) return(NULL)
    if (!onglet_autorise(session_user$u, "historique")) return(NULL)
    div(class = "etat-modif", style = "margin-bottom:12px;font-size:13px;",
        strong("Modifications non enregistrées."),
        " Onglet Historique, « Enregistrer une version » : sinon elles seront ",
        "perdues en quittant cette année.")
  })
  
  output$bandeau_verrou <- renderUI({
    if (modifiable()) return(NULL)
    if (verrouille()) {
      div(class = "verrou",
          strong("Année verrouillée - consultation seule."),
          " Les indicateurs, les calculs et l'historique restent visibles, ",
          "mais aucune modification n'est possible. Le déverrouillage se ",
          "fait depuis l'écran des années.")
    } else {
      div(class = "verrou",
          strong("Consultation seule."),
          " Seule la dernière année de ce périmètre est modifiable par un ",
          "chef de service. Contacter un administrateur pour toute ",
          "correction sur une année antérieure.")
    }
  })
  
  # Les boutons de modification n'existent tout simplement pas quand
  # l'année est verrouillee : mieux vaut les faire disparaitre que les
  # griser, l'utilisateur ne se demande pas pourquoi ils ne repondent
  # pas. Le module Années refuse de toute facon l'enregistrement.
  output$boutons_indicateurs <- renderUI({
    if (!modifiable()) {
      return(div(class = "aide", "Année verrouillée : aucune modification."))
    }
    tagList(
      actionButton("btn_ajouter",   "Ajouter", class = "btn-primary"),
      actionButton("btn_modifier",  "Modifier"),
      actionButton("btn_supprimer", "Supprimer"))
  })
  
  output$boutons_historique <- renderUI({
    tagList(
      if (modifiable())
        actionButton("btn_enregistrer", "Enregistrer une version",
                     class = "btn-primary"),
      actionButton("btn_restaurer", "Restaurer la version sélectionnée"),
      if (modifiable())
        actionButton("btn_annuler", "Annuler mes modifications"))
  })
  
  
  ## ================================================================ ##
  ##  G. L'ETAT DU PARAMETRAGE                                        ##
  ## ================================================================ ##
  
  rv <- reactiveValues(
    config             = list(),
    valeurs            = list(),
    edit_id            = NULL,
    config_enregistree = list(),
    maj_versions       = 0,
    termes_edit        = NULL,
    ops_edit           = NULL
  )
  
  graphs_faits <- reactiveValues(ids = character(0))

  # GÉNÉRATION DES CURSEURS
  # Le navigateur garde en mémoire la dernière position de chaque widget
  # et la renvoie au serveur sous le même identifiant. Quand le code
  # change lui-même les valeurs simulées (ouverture d'une autre année,
  # retour à la base, modification ou import d'un indicateur), le
  # serveur recevait donc encore l'ANCIENNE position du curseur, la
  # prenait pour un geste de l'utilisateur et écrasait la nouvelle
  # valeur avec : les curseurs d'une année « contaminaient » la suivante.
  #
  # Remède : un numéro de génération dans l'identifiant de chaque widget
  # (num_<génération>_<id>). Chaque fois que le code impose de nouvelles
  # valeurs, la génération augmente : de nouveaux widgets sont créés
  # sous de nouveaux noms, et les positions périmées, restées sous les
  # anciens noms, ne sont plus jamais lues. Aucune course possible entre
  # le serveur et le navigateur.
  gen_curseurs <- reactiveVal(0L)
  id_num <- function(id, gen = gen_curseurs()) paste0("num_", gen, "_", id)
  id_sld <- function(id, gen = gen_curseurs()) paste0("sld_", gen, "_", id)

  # Seul point d'entrée pour imposer des valeurs simulées depuis le
  # code. Un geste de l'utilisateur, lui, passe par l'observateur de
  # synchronisation des curseurs, qui écrit rv$valeurs directement.
  imposer_valeurs <- function(vals) {
    rv$valeurs <- vals
    gen_curseurs(isolate(gen_curseurs()) + 1L)
  }

  # Chargement du parametrage a l'ouverture d'une année. Tout est
  # reinitialise : les graphiques déjà construits appartenaient a
  # l'année précédente, et leurs fonctions de rendu doivent être
  # reassignees pour la nouvelle.
  # Recharge integralement les donnees de l'année courante depuis le
  # disque - la même logique que l'ouverture d'une année, mais
  # reutilisable a la demande (bouton "Actualiser"), pas seulement au
  # moment du changement de nav$slug/nav$année.
  charger_donnees_annee <- function() {
    if (is.null(nav$slug) || is.null(nav$annee)) return(invisible())
    cfg <- config_annee(nav$slug, nav$annee)
    if (is.null(cfg)) cfg <- list()
    rv$config             <- cfg
    rv$config_enregistree <- cfg
    imposer_valeurs(valeurs_de_base(cfg))
    rv$edit_id            <- NULL
    rv$maj_versions       <- rv$maj_versions + 1
    graphs_faits$ids      <- character(0)
    
    # Les deux listes "stables" (curseurs partagés, lignes de
    # graphiques) ne se reconstruisent QUE si leur contenu change
    # réellement - c'est ce qui évite un clignotement à chaque couleur
    # modifiée. Si la nouvelle année utilise exactement les mêmes codes
    # que l'ancienne, rien ne se reconstruirait : les vider ici force la
    # reconstruction des graphiques (graphs_faits vient d'être remis à
    # zéro, leurs fonctions de rendu doivent être réassignées).
    #
    # Attention : ce vidage NE SUFFISAIT PAS à protéger les curseurs.
    # Le navigateur continuait d'envoyer l'ancienne position sous le
    # même identifiant, et l'observateur de synchronisation la prenait
    # pour un geste de l'utilisateur. C'est imposer_valeurs(), plus
    # haut, qui règle ce problème en changeant de génération.
    curseurs_a_afficher_stable(character(0))
    signature_indicateurs(character(0))
  }
  
  observeEvent(list(nav$slug, nav$annee), {
    charger_donnees_annee()
  })
  
  # Le bouton "Actualiser" de la barre du haut : un seul bouton, visible
  # sur chaque page, qui relit tout ce qui peut avoir change sur le
  # disque - l'arborescence ET l'année en cours s'il y en a une, plus
  # les compteurs qui forcent les autres écrans (années, utilisateurs) a
  # se recalculer. Un filet de sécurité, notamment utile des que
  # plusieurs personnes travaillent en même temps sur les mêmes
  # fichiers : cette session ne voit jamais automatiquement ce qu'une
  # autre vient d'enregistrer, ce bouton force la mise a jour.
  observeEvent(input$actualiser_page, {
    nav$ref <- charger_referentiel()
    nav$directions <- charger_directions()
    charger_donnees_annee()
    nav$maj_annees <- nav$maj_annees + 1
    utilisateurs_version(utilisateurs_version() + 1)
    showNotification("Page actualisée.", type = "message", duration = 3)
  })
  
  indicateurs <- reactive(rv$config)
  
  # Les identifiants qui recoivent un curseur : toutes les mesures, plus
  # les indicateurs calcules declares pilotables.
  pilotes <- reactive(indicateurs_pilotes(indicateurs()))
  
  # La référence n'utilise JAMAIS les curseurs : elle applique les
  # formules aux seules valeurs de base.
  base      <- reactive(valeurs_de_base(indicateurs()))
  reference <- reactive(calculer_tout(indicateurs(), base()))
  
  resultats <- reactive(calculer_tout(indicateurs(), rv$valeurs, pilotes()))
  
  # Valeur de base de chaque indicateur pilotable : sa saisie pour une
  # mesure, son resultat calcule pour un indicateur calcule.
  bases_pilotes <- reactive({
    ref <- reference()
    b <- list()
    for (i in indicateurs()) {
      if (identical(i$type, "saisie")) {
        b[[i$id]] <- as.numeric(i$valeur)
      } else if (isTRUE(i$pilotable)) {
        x <- as.numeric(ref[[i$id]])
        b[[i$id]] <- if (is.finite(x)) x else 0
      }
    }
    b
  })
  
  # Tient rv$valeurs aligne sur la liste des pilotables.
  observe({
    bp <- bases_pilotes()
    vals <- isolate(rv$valeurs)
    change <- FALSE
    for (id in names(bp)) {
      if (is.null(vals[[id]]) || !is.finite(vals[[id]])) {
        vals[[id]] <- bp[[id]]
        change <- TRUE
      }
    }
    for (id in setdiff(names(vals), names(bp))) {
      vals[[id]] <- NULL
      change <- TRUE
    }
    if (change) rv$valeurs <- vals
  })
  
  output$alerte_config <- renderUI({
    casse <- references_cassees(indicateurs())
    if (length(casse) == 0) return(NULL)
    div(class = "alerte",
        strong("Formules incoherentes."),
        paste0(" Des calculs designent des indicateurs absents : ",
               paste(casse, collapse = ", "),
               ". Corrige-les dans l'onglet Indicateurs et calculs."))
  })
  
  # Les indicateurs a afficher en graphique se choisissent desormais
  # depuis le formulaire de l'indicateur lui-même (case a cocher
  # "Simulation"/"Evolution") - voir graph_ids_actifs()/evo_ids_actifs()
  # plus bas, qui derivent la liste directement de la configuration au
  # lieu d'une case a cocher indépendante et non persistee.
  
  
  ## ---- Viser une valeur (resolution a l'envers) --------------------- ##
  #
  #  Aucune ecriture dans rv$config ni rv$valeurs : c'est un calcul
  #  exploratoire en lecture seule, disponible même sur une année en
  #  consultation. La carte se reconstruit sur signature_indicateurs()
  #  (id + nom), jamais sur indicateurs() en direct - une couleur
  #  changee ailleurs ne doit pas reinitialiser la selection en cours.
  output$carte_resoudre <- renderUI({
    sig <- signature_indicateurs()
    if (length(sig) == 0) return(NULL)
    inds <- isolate(indicateurs())
    calculs <- Filter(function(i) identical(i$type, "calcule"), inds)
    if (length(calculs) == 0) return(NULL)
    
    choix_ind <- stats::setNames(vapply(calculs, function(i) i$id, character(1)),
                                 vapply(calculs, function(i) i$nom, character(1)))
    sel_actuel <- isolate(input$resol_indicateur)
    sel_ind <- if (!is.null(sel_actuel) && sel_actuel %in% choix_ind) sel_actuel
    else unname(choix_ind[1])
    
    div(class = "carte",
        h4("Viser une valeur"),
        div(class = "aide",
            "Choisir un indicateur calculé, la valeur que tu veux qu'il atteigne, et le ",
            "terme de sa formule à faire varier pour y arriver - les autres restant à ",
            "leur valeur actuelle."),
        fluidRow(
          column(4, selectInput("resol_indicateur", "Indicateur",
                                choices = choix_ind, selected = sel_ind)),
          column(3, numericInput("resol_cible", "Valeur visée", value = NA)),
          column(3, uiOutput("resol_choix_terme")),
          column(2, div(style = "padding-top:24px;",
                        actionButton("resol_calculer", "Calculer",
                                     class = "btn-primary btn-sm")))
        ),
        uiOutput("resol_resultat"))
  })
  
  # Les termes proposes dependent de l'indicateur choisi : jamais une
  # constante écrite dans la formule, qui n'est pas un levier ajustable.
  output$resol_choix_terme <- renderUI({
    req(input$resol_indicateur)
    ind <- Find(function(i) identical(i$id, input$resol_indicateur), indicateurs())
    if (is.null(ind)) return(NULL)
    termes_var <- Filter(function(t) identical(t$genre, "indicateur"), ind$termes)
    if (length(termes_var) == 0) {
      return(div(class = "aide", style = "padding-top:32px;", "Aucun terme ajustable."))
    }
    ids_t <- vapply(termes_var, function(t) t$id, character(1))
    inds <- indicateurs()
    noms_t <- vapply(ids_t, function(id) {
      k <- Find(function(i) identical(i$id, id), inds)
      if (is.null(k)) id else k$nom
    }, character(1))
    selectInput("resol_terme", "Resoudre pour",
                choices = stats::setNames(ids_t, noms_t))
  })
  
  observeEvent(input$resol_calculer, {
    req(input$resol_indicateur, input$resol_terme)
    ind <- Find(function(i) identical(i$id, input$resol_indicateur), indicateurs())
    cible <- input$resol_cible
    
    if (is.null(ind)) return()
    if (is.null(cible) || !is.finite(cible)) {
      output$resol_resultat <- renderUI(
        div(class = "alerte", "Indiquer une valeur cible valide."))
      return()
    }
    
    # Les valeurs SIMULEES actuelles servent de référence pour tous les
    # autres termes : cohérent avec l'esprit exploratoire de l'onglet -
    # "etant donne ou j'en suis avec mes curseurs, qu'est-ce qu'il me
    # faudrait pour X ?"
    r <- resoudre_pour_cible(ind, resultats(), cible, input$resol_terme)
    
    if (!isTRUE(r$ok)) {
      output$resol_resultat <- renderUI(div(class = "alerte", r$message))
    } else {
      nom_terme <- Find(function(i) identical(i$id, input$resol_terme),
                        indicateurs())$nom
      output$resol_resultat <- renderUI(
        div(class = "etat-ok",
            paste0("Pour que ", ind$nom, " atteigne ", fmt(cible), ", il faut que ",
                   nom_terme, " vaille ", fmt(r$valeur), ".")))
    }
  })
  
  
  ## ================================================================ ##
  ##  H. GRAPHIQUE D'EVOLUTION PLURIANNUELLE                          ##
  ## ================================================================ ##
  
  # Les indicateurs actifs pour chaque rubrique : plus une case a
  # cocher indépendante, mais un réglage propre a chaque indicateur
  # (voir le formulaire d'ajout/modification), donc persiste avec lui
  # d'une session a l'autre - contrairement a l'ancienne selection, qui
  # ne survivait pas a la fermeture de l'outil.
  graph_ids_actifs <- reactive({
    vapply(Filter(function(i) isTRUE(i$graphe_simulation), indicateurs()),
           function(i) i$id, character(1))
  })
  
  # A la difference de graph_ids_actifs(), celle-ci ne peut pas se
  # fonder sur indicateurs() (= rv$config, l'année EN COURS DE
  # CHARGEMENT) : l'evolution vit maintenant sur l'écran des années,
  # ou aucune année precise n'est forcement ouverte. Elle s'appuie donc
  # directement sur le disque, a travers indicateurs_disponibles() -
  # qui retient déjà, pour chaque code, le réglage de l'année la plus
  # recente (même règle que pour le nom et la couleur). rv$maj_versions
  # la fait recalculer des qu'un enregistrement a pu changer ce
  # réglage.
  evo_ids_actifs <- reactive({
    req(nav$slug)
    rv$maj_versions
    d <- indicateurs_disponibles(nav$slug)
    if (nrow(d) == 0) return(character(0))
    d$id[d$graphe_evolution]
  })
  
  # La carte "Période + couleurs" et le graphique se reconstruisent
  # quand l'ensemble des indicateurs coches change - jamais a chaque
  # frappe dans une couleur ou chaque choix d'année, puisque ces
  # widgets lisent leur propre valeur précédente via isolate() avant de
  # se redessiner. Sans ca, choisir une couleur pour un indicateur puis
  # cocher un second effacerait la première - le même piege que celui
  # qui vidait autrefois les cases a cocher des graphiques.
  output$zone_evolution <- renderUI({
    ids <- evo_ids_actifs()
    if (is.null(ids) || length(ids) == 0) {
      return(div(class = "carte aide",
                 "Coche un ou plusieurs indicateurs ci-dessus."))
    }
    req(nav$slug)
    annees_tri <- sort(annees_renseignees(nav$slug))
    if (length(annees_tri) == 0) {
      return(div(class = "carte aide", "Aucune annee enregistree."))
    }
    
    db_actuel <- isolate(input$evo_debut)
    df_actuel <- isolate(input$evo_fin)
    sel_debut <- if (!is.null(db_actuel) && db_actuel %in% annees_tri) db_actuel
    else annees_tri[1]
    sel_fin   <- if (!is.null(df_actuel) && df_actuel %in% annees_tri) df_actuel
    else annees_tri[length(annees_tri)]
    
    d <- indicateurs_disponibles(nav$slug)
    
    tagList(
      div(class = "carte",
          h4("Période"),
          fluidRow(
            column(3, selectInput("evo_debut", "Année de départ",
                                  choices = annees_tri, selected = sel_debut)),
            column(3, selectInput("evo_fin", "Année d'arrivée",
                                  choices = annees_tri, selected = sel_fin))
          ),
          h4("Couleurs des courbes"),
          do.call(fluidRow, lapply(ids, function(id) {
            nom <- d$nom[d$id == id]
            nom <- if (length(nom) > 0) nom[1] else id
            
            # La couleur déjà tapée par l'utilisateur est préservée :
            # sinon elle serait perdue dès qu'un autre indicateur est
            # coché ou décoché, puisque toute la carte se reconstruit.
            actuel <- isolate(input[[paste0("colevo_", id)]])
            coul <- if (!is.null(actuel) && nzchar(actuel)) {
              actuel
            } else if ("couleur" %in% names(d) && any(d$id == id)) {
              couleur_valide(d$couleur[d$id == id][1])
            } else {
              "#17548C"
            }
            
            column(3,
                   colourpicker::colourInput(paste0("colevo_", id), nom,
                                             value = coul, width = "100%"))
          }))),
      div(class = "carte", plotly::plotlyOutput("graph_evolution",
                                                height = "460px")),
      div(class = "carte",
          h4("Variation sur la période"),
          DT::DTOutput("tbl_evolution")))
  })
  
  ## ---- Construction des graphiques (plot_ly direct) --------------- ##
  #
  # POURQUOI PAS ggplotly() : il construit d'abord un graphique ggplot
  # complet, puis le TRADUIT en plotly - environ 0,4 s par graphique,
  # mesuré. L'écran de simulation en affiche plusieurs, et chacun se
  # recalcule à CHAQUE mouvement de curseur : la traduction coûtait plus
  # cher que tout le reste de l'outil. plot_ly() construit directement
  # le graphique final, sans étape intermédiaire.
  #
  # Trois fabriques, réutilisées par tous les écrans : un seul endroit
  # pour l'apparence des courbes, des projections et des barres.

  # Années en abscisse : axe CATÉGORIEL, dans l'ordre chronologique - un
  # axe numérique afficherait 2 022,5 entre deux années. TOUTES les
  # années de la plage sont présentes, même sans aucune donnée : sinon
  # l'axe sauterait directement de 2022 à 2024 et le trou passerait
  # inaperçu.
  axe_annees <- function(annees) {
    a <- as.integer(annees)
    a <- a[!is.na(a)]
    plage <- if (length(a) == 0) integer(0) else seq(min(a), max(a))
    list(title = "", type = "category", categoryorder = "array",
         categoryarray = as.character(plage), gridcolor = "#ECEFF1")
  }

  # Une courbe par série (colonne `serie` de d), couleurs nommées par
  # série. d : annee, valeur, texte (+ la colonne de série). Une valeur
  # NA interrompt la courbe (connectgaps = FALSE) : c'est ce qui rend
  # visibles les années manquantes (voir completer_annees).
  # proj : prolongement estimé, 2 lignes par série (dernier point réel
  # puis estimation, colonne estime), tracé en pointillé avec un point
  # creux - ou NULL.
  plotly_courbes <- function(d, serie, couleurs, proj = NULL, legende = TRUE) {
    p <- plotly::plot_ly()
    for (s in names(couleurs)) {
      ds <- d[as.character(d[[serie]]) == s, , drop = FALSE]
      if (nrow(ds) == 0) next
      ds <- ds[order(as.integer(ds$annee)), , drop = FALSE]
      coul <- couleurs[[s]]
      p <- plotly::add_trace(p, x = ds$annee, y = ds$valeur, type = "scatter",
                             mode = "lines+markers", name = s, legendgroup = s,
                             showlegend = legende, connectgaps = FALSE,
                             text = ds$texte, hoverinfo = "text",
                             line = list(color = coul, width = 2.5),
                             marker = list(color = coul, size = 8))
      if (!is.null(proj)) {
        ps <- proj[as.character(proj[[serie]]) == s, , drop = FALSE]
        if (nrow(ps) == 2) {
          ps <- ps[order(ps$estime), , drop = FALSE]
          p <- plotly::add_trace(p, x = ps$annee, y = ps$valeur, type = "scatter",
                                 mode = "lines", legendgroup = s, showlegend = FALSE,
                                 hoverinfo = "skip",
                                 line = list(color = coul, width = 2.5, dash = "dash"))
          p <- plotly::add_trace(p, x = ps$annee[2], y = ps$valeur[2], type = "scatter",
                                 mode = "markers", legendgroup = s, showlegend = FALSE,
                                 text = ps$texte[2], hoverinfo = "text",
                                 marker = list(symbol = "circle-open", size = 11,
                                               color = coul, line = list(width = 2.5)))
        }
      }
    }
    annees <- c(d$annee, if (!is.null(proj)) proj$annee)
    plotly::layout(p, xaxis = axe_annees(annees),
                   yaxis = list(title = "", zeroline = FALSE, gridcolor = "#ECEFF1"),
                   margin = list(l = 10, r = 10, t = 20, b = 20),
                   hovermode = "closest",
                   legend = list(orientation = "h", y = -0.12))
  }

  # Deux barres, base et simulation, pour un indicateur.
  plotly_barres_simulation <- function(lib, ref, val, coul) {
    plafond <- 1.2 * max(c(ref, val), na.rm = TRUE)
    if (!is.finite(plafond) || plafond <= 0) plafond <- 1
    etats <- c("Base", "Simulation")
    plotly::plot_ly(x = factor(etats, levels = etats), y = c(ref, val), type = "bar",
                    marker = list(color = c("#C7D2DB", coul)),
                    text = paste0(htmltools::htmlEscape(lib), "<br>", etats, " : ",
                                  vapply(c(ref, val), fmt, character(1))),
                    hoverinfo = "text", textposition = "none") |>
      plotly::layout(title = list(text = paste0("<b>", htmltools::htmlEscape(lib), "</b>"),
                                  x = 0.02, font = list(size = 13)),
                     xaxis = list(title = ""),
                     yaxis = list(title = "", range = c(0, plafond), gridcolor = "#ECEFF1"),
                     bargap = 0.45, showlegend = FALSE,
                     margin = list(l = 10, r = 10, t = 36, b = 20))
  }

  # Titre d'un panneau, pour les graphiques empilés par indicateur.
  titre_panneau <- function(p, titre) {
    plotly::layout(p, annotations = list(list(
      text = paste0("<b>", htmltools::htmlEscape(titre), "</b>"),
      x = 0, y = 1.02, xref = "paper", yref = "paper", xanchor = "left",
      yanchor = "bottom", showarrow = FALSE)))
  }

  donnees_evolution <- reactive({
    req(nav$slug)
    rv$maj_versions
    ids <- evo_ids_actifs()
    if (is.null(ids) || length(ids) == 0) return(NULL)
    db <- input$evo_debut
    df <- input$evo_fin
    series_indicateurs(nav$slug, ids,
                       annee_debut = if (!is.null(db) && nzchar(db)) db else NULL,
                       annee_fin   = if (!is.null(df) && nzchar(df)) df else NULL)
  })
  
  # Un seul grand graphique, une couleur par indicateur - lue en direct
  # depuis les sélecteurs "colevo_<id>" ci-dessus, pas depuis une
  # valeur enregistrée : le trait change dès que la couleur est
  # modifiée, sans avoir besoin d'enregistrer une version.
  #
  # ATTENTION MELANGEE : des indicateurs d'ordres de grandeur tres
  # differents (un montant en millions et un taux en pourcentage) sur
  # le même axe ecrasent visuellement le plus petit. C'est le prix d'un
  # graphique unique plutot que des panneaux separes - a choisir des
  # indicateurs comparables pour cette vue.
  output$graph_evolution <- plotly::renderPlotly({
    d <- donnees_evolution()
    if (is.null(d) || nrow(d) == 0) return(plotly::plotly_empty())
    
    ids_presents <- unique(d$id)
    noms_presents <- vapply(ids_presents, function(id) unique(d$nom[d$id == id])[1],
                            character(1))
    couleurs <- stats::setNames(
      vapply(ids_presents, function(id) {
        couleur_valide(input[[paste0("colevo_", id)]], "#17548C")
      }, character(1)),
      noms_presents)
    
    d$texte <- paste0(d$nom, "<br>", d$annee, " : ", sapply(d$valeur, fmt))
    
    # Estimation de l'année suivante, calculee automatiquement a partir
    # de la dernière année affichee : droite de tendance (projeter_tendance,
    # Analyse_V4.R) prolongee d'un an, tracee en pointille depuis le
    # dernier point reel. Rien n'est enregistre : c'est une lecture de
    # tendance, recalculee a chaque affichage. Un indicateur avec moins
    # de 2 années n'a pas de tendance possible et n'est pas prolonge.
    proj <- do.call(rbind, lapply(ids_presents, function(id) {
      s <- d[d$id == id & is.finite(d$valeur), c("annee", "valeur"), drop = FALSE]
      p1 <- projeter_tendance(s, 1)
      if (!isTRUE(p1$ok)) return(NULL)
      derniere <- s[which.max(as.integer(s$annee)), ]
      nom <- noms_presents[[id]]
      pr <- p1$projections[1, ]
      fourchette <- if (is.finite(pr$borne_basse))
        paste0("<br>fourchette probable : ", fmt(pr$borne_basse), " à ", fmt(pr$borne_haute))
      else ""
      data.frame(
        nom = nom,
        annee = c(derniere$annee, pr$annee),
        valeur = c(derniere$valeur, pr$valeur),
        texte = c(paste0(nom, "<br>", derniere$annee, " : ", fmt(derniere$valeur)),
                  paste0(nom, "<br>", pr$annee, " (estimation) : ", fmt(pr$valeur),
                         fourchette, "<br>fiabilité : ", p1$fiabilite)),
        estime = c(FALSE, TRUE),
        stringsAsFactors = FALSE)
    }))
    
    # Une année absente de l'historique interrompt la courbe, comme
    # partout ailleurs (completer_annees, Analyse_V4.R).
    p <- plotly_courbes(completer_annees(d, c("id", "nom")), "nom", couleurs, proj)

    # Les variations inhabituelles des indicateurs affichés, entourées de
    # rouge : la même source que le tableau « Variations inhabituelles »
    # en dessous, donc jamais de désaccord entre les deux.
    a <- donnees_anomalies()
    if (!is.null(a) && nrow(a) > 0) {
      a <- a[a$id %in% ids_presents, , drop = FALSE]
      if (nrow(a) > 0) {
        p <- plotly::add_trace(
          p, x = a$annee, y = a$valeur, type = "scatter", mode = "markers",
          name = "Variation inhabituelle", showlegend = TRUE,
          text = paste0(a$nom, "<br>", a$annee, " : variation inhabituelle de ",
                        ifelse(a$variation_pct > 0, "+", ""),
                        vapply(a$variation_pct, fmt, character(1), dec = 1), " %"),
          hoverinfo = "text",
          marker = list(symbol = "circle-open", size = 18, color = "#C0392B",
                        line = list(width = 2.5)))
      }
    }
    p
  })
  
  outputOptions(output, "graph_evolution", suspendWhenHidden = FALSE)
  
  # Colore une colonne de texte déjà mise en forme (ex. "+12,3 %") a
  # partir d'une colonne numérique CACHEE du même tableau : rouge si
  # negatif, vert si positif, couleur par defaut a zero. Passer par une
  # colonne numérique séparée évite d'avoir à ré-analyser le texte
  # affiche (signe, virgule decimale, symbole %), qui casserait a la
  # première variation de format.
  #
  # paires : vecteur nommé, nom = colonne visible, valeur = colonne
  # numérique cachee correspondante.
  table_coloree <- function(df, paires, opts = list(dom = "t", paging = FALSE)) {
    caches <- unname(paires)
    # DT compte les colonnes a partir de 0 quand rownames = FALSE.
    opts$columnDefs <- c(opts$columnDefs,
                         list(list(visible = FALSE,
                                   targets = match(caches, names(df)) - 1)))
    dt <- DT::datatable(df, rownames = FALSE, selection = "none", options = opts)
    for (k in seq_along(paires)) {
      dt <- DT::formatStyle(dt, names(paires)[k], valueColumns = paires[[k]],
                            color = DT::styleInterval(c(-1e-9, 1e-9),
                                                      c("#993A2B", "inherit", "#1E7A45")))
    }
    dt
  }
  
  output$tbl_evolution <- DT::renderDT({
    req(nav$slug)
    ids <- evo_ids_actifs()
    vide <- data.frame(Indicateur = character(0), "Debut" = character(0),
                       Fin = character(0), "Valeur de depart" = character(0),
                       "Valeur d'arrivee" = character(0), "Ecart" = character(0),
                       "Evolution" = character(0),
                       .ecart_num = numeric(0), .evo_num = numeric(0),
                       stringsAsFactors = FALSE, check.names = FALSE)
    names(vide) <- c("Indicateur", "Début", "Fin", "Valeur de départ",
                     "Valeur d'arrivée", "Écart", "Évolution",
                     ".ecart_num", ".evo_num")
    if (is.null(ids) || length(ids) == 0)
      return(table_coloree(vide, c("Écart" = ".ecart_num", "Évolution" = ".evo_num")))
    
    db <- input$evo_debut
    df <- input$evo_fin
    d <- indicateurs_disponibles(nav$slug)
    lignes <- lapply(ids, function(x) {
      e <- evolution_resumee(nav$slug, x,
                             annee_debut = if (!is.null(db) && nzchar(db)) db else NULL,
                             annee_fin   = if (!is.null(df) && nzchar(df)) df else NULL)
      nom <- d$nom[d$id == x]
      ligne <- data.frame(
        Indicateur = if (length(nom) > 0) nom[1] else x,
        Debut = if (is.na(e$debut)) "--" else e$debut,
        Fin   = if (is.na(e$fin)) "--" else e$fin,
        "Valeur de depart"  = fmt(e$valeur_debut),
        "Valeur d'arrivee"  = fmt(e$valeur_fin),
        Ecart = if (is.finite(e$ecart))
          paste0(if (e$ecart > 0) "+" else "", fmt(e$ecart)) else "--",
        "Evolution" = if (is.finite(e$evolution_pct))
          paste0(if (e$evolution_pct > 0) "+" else "",
                 fmt(e$evolution_pct), " %") else "--",
        .ecart_num = if (is.finite(e$ecart)) e$ecart else 0,
        .evo_num = if (is.finite(e$evolution_pct)) e$evolution_pct else 0,
        stringsAsFactors = FALSE, check.names = FALSE)
      names(ligne) <- names(vide)
      ligne
    })
    table_coloree(do.call(rbind, lignes),
                  c("Écart" = ".ecart_num", "Évolution" = ".evo_num"),
                  opts = list(dom = "t", paging = FALSE, ordering = FALSE,
                              columnDefs = list(list(className = "dt-right",
                                                     targets = 3:6))))
  })

  ## ---- Variations inhabituelles (détection d'anomalies) ----------- ##
  #
  # Tout le calcul vit dans Analyse_V4.R (detecter_anomalies_perimetre,
  # testé en console) : l'interface choisit les indicateurs, la période
  # et le seuil, puis met en forme.

  # Le seuil saisi, ramené à 30 % s'il est vide ou absurde : un champ
  # numérique vidé renvoie NA, et un seuil nul signalerait tout.
  ano_seuil <- reactive({
    s <- suppressWarnings(as.numeric(input$ano_seuil))
    if (length(s) != 1 || !is.finite(s) || s <= 0) 30 else s
  })

  # Même période que l'évolution (champs De / À), quand ils existent :
  # ils n'apparaissent que si au moins un indicateur est coché
  # « Évolution » - sans eux, toute la période est examinée.
  periode_evolution <- reactive({
    db <- input$evo_debut
    df <- input$evo_fin
    list(debut = if (!is.null(db) && nzchar(db)) db else NULL,
         fin   = if (!is.null(df) && nzchar(df)) df else NULL)
  })

  donnees_anomalies <- reactive({
    req(nav$slug)
    rv$maj_versions
    dispo <- indicateurs_disponibles(nav$slug)
    if (nrow(dispo) == 0) return(NULL)
    p <- periode_evolution()
    a <- detecter_anomalies_perimetre(nav$slug, dispo$id, seuil_pct = ano_seuil(),
                                      annee_debut = p$debut, annee_fin = p$fin)
    if (nrow(a) == 0) return(a)
    # Les plus fortes variations d'abord : c'est par elles qu'on commence.
    a[order(-abs(a$variation_pct)), , drop = FALSE]
  })

  output$tbl_anomalies <- DT::renderDT({
    a <- donnees_anomalies()
    entetes <- c("Indicateur", "Année", "Valeur", "Variation sur un an",
                 "Hors norme sur toute la série ?")
    if (is.null(a) || nrow(a) == 0) {
      vide <- data.frame(matrix(character(0), ncol = 5), stringsAsFactors = FALSE)
      names(vide) <- entetes
      return(DT::datatable(vide, rownames = FALSE, selection = "none",
                           options = list(dom = "t", paging = FALSE,
                                          language = list(emptyTable = paste0(
                                            "Aucune variation au-delà de ", fmt(ano_seuil(), 0),
                                            " % sur la période.")))))
    }
    df <- data.frame(
      a$nom, a$annee, vapply(a$valeur, fmt, character(1)),
      paste0(ifelse(a$variation_pct > 0, "+", ""),
             vapply(a$variation_pct, fmt, character(1), dec = 1), " %"),
      libelle_confirmation_iqr(a$anomalie_iqr),
      stringsAsFactors = FALSE)
    names(df) <- entetes
    # Pas de vert/rouge ici, contrairement au tableau d'évolution : une
    # forte HAUSSE des réclamations n'a rien d'une bonne nouvelle. Le
    # sens d'une variation dépend de l'indicateur, pas de son signe.
    DT::datatable(df, rownames = FALSE, selection = "none",
                  options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                 columnDefs = list(list(className = "dt-right",
                                                        targets = 2:3))))
  })

  ## ---- 3 et 4. Simulation : une ligne par graphique -------------- ##
  
  # Fabrique le bloc cellule + curseur d'un indicateur pilotable.
  # Fonction ordinaire et non un output : elle est appelee depuis le
  # renderUI qui construit toute la page, donc pas de sortie dynamique
  # supplementaire a maintenir.
  bloc_curseur <- function(id, gen) {
    ind <- Find(function(i) identical(i$id, id), indicateurs())
    if (is.null(ind)) return(NULL)
    
    bp  <- bases_pilotes()
    ref <- as.numeric(bp[[id]])
    if (is.null(ref) || !is.finite(ref)) ref <- 0
    
    # isolate : sans lui, le bloc dependrait de rv$valeurs et se
    # reconstruirait a chaque mouvement de souris, rendant le
    # glissement impossible.
    val <- isolate(rv$valeurs[[id]])
    if (is.null(val) || !is.finite(val)) val <- ref
    
    b <- borne_curseur(ref)
    val <- min(max(val, 0), b)
    
    # Même calcul que dans l'observateur de synchronisation : voir
    # pas_curseur() (Moteur_V4.R).
    pas <- pas_curseur(ind$curseur_pas, b)

    # Absent des versions enregistrees avant l'ajout de ce réglage : la
    # glissiere reste affichee par defaut (is.null couvre ce cas).
    avec_glissiere <- is.null(ind$curseur_slider) || isTRUE(ind$curseur_slider)
    
    tagList(
      div(style = "font-size:12.5px;font-weight:600;", ind$nom,
          if (identical(ind$type, "calcule"))
            span(class = "force", " (valeur forcée)")),
      numericInput(id_num(id, gen), NULL,
                   value = val, min = 0, max = b, step = pas, width = "150px"),
      # Sans glissière côté client, son input renvoie simplement NULL :
      # l'observateur de synchronisation des curseurs (plus bas) le sait
      # déjà et se rabat sur la cellule de saisie sans qu'il faille y
      # toucher.
      if (avec_glissiere)
        sliderInput(id_sld(id, gen), NULL,
                    min = 0, max = b, value = val, step = pas,
                    ticks = FALSE, width = "100%"),
      div(class = "base", "base : ", fmt(ref))
    )
  }
  
  # Les curseurs vraiment utiles, tous graphiques coches confondus.
  # Union et non liste par graphique : si deux graphiques dependent du
  # même indicateur, on ne peut pas dupliquer son curseur - Shiny
  # n'autorise pas deux widgets avec le même identifiant sur une page.
  # Un seul curseur partage, qui pilote les deux graphiques a la fois,
  # est la seule solution correcte : il n'existe qu'une seule valeur
  # simulee par indicateur.
  # curseurs_a_afficher() se RECALCULE a chaque changement de
  # indicateurs() (une couleur y compris), mais son RESULTAT ne change
  # que si l'ensemble des curseurs utiles change vraiment. Un reactive()
  # ordinaire ne fait pas cette distinction : il invalide ses abonnes a
  # chaque recalcul, même quand la valeur obtenue est identique. On
  # ajoute donc un etage de memoire (reactiveVal + comparaison) qui ne
  # notifie zone_curseurs_auto QUE si le contenu a reellement bouge -
  # jamais pour une simple couleur, qui ne fait pas partie du calcul.
  curseurs_a_afficher_brut <- reactive({
    ids <- graph_ids_actifs()
    inds <- indicateurs()
    if (length(ids) == 0) character(0)
    else unique(unlist(lapply(ids, function(id) curseurs_utiles(id, inds))))
  })
  curseurs_a_afficher_stable <- reactiveVal(character(0))
  observe({
    nouveaux <- sort(curseurs_a_afficher_brut())
    if (!identical(nouveaux, sort(isolate(curseurs_a_afficher_stable())))) {
      curseurs_a_afficher_stable(curseurs_a_afficher_brut())
    }
  })
  curseurs_a_afficher <- curseurs_a_afficher_stable
  
  # Même principe pour les LIGNES de graphiques : une signature qui ne
  # change que si un indicateur apparait, disparait ou est renomme -
  # jamais pour une couleur. C'est ce qui empechait, avant ce correctif,
  # que choisir une couleur ne detruise et ne recree tous les
  # colourInput de la page - un clignotement visible, et le selecteur
  # qui se refermait en plein choix.
  signature_indicateurs <- reactiveVal(character(0))
  observe({
    inds <- indicateurs()
    nouvelle <- vapply(inds, function(i) paste(i$id, i$nom, sep = "\u0001"),
                       character(1))
    if (!identical(nouvelle, isolate(signature_indicateurs()))) {
      signature_indicateurs(nouvelle)
    }
  })
  
  output$bandeau_simulation <- renderUI({
    inds <- indicateurs()
    if (length(inds) == 0) {
      return(div(class = "accueil",
                 strong("Aucun indicateur pour cette année."), br(),
                 "Aller dans l'onglet ", strong("Indicateurs et calculs"),
                 " pour créer les mesures, puis les indicateurs calculés qui en ",
                 "découlent, et cocher ensuite ceux à représenter.", br(), br(),
                 "Pour repartir du paramétrage d'une année précédente plutôt que ",
                 "de tout ressaisir, retourner à l'écran des années et utiliser ",
                 "l'option de reprise."))
    }
    if (length(pilotes()) == 0) return(NULL)
    div(style = "margin-bottom:12px;",
        actionButton("btn_base",
                     "Remettre tous les curseurs à la valeur de base"))
  })
  
  # Le panneau de curseurs : un seul, partagé, à gauche. Il se
  # reconstruit quand la liste des curseurs utiles change (graphique
  # coché/décoché, ou configuration modifiée) - jamais à chaque
  # mouvement de souris, puisque bloc_curseur() lit rv$valeurs via
  # isolate().
  output$zone_curseurs_auto <- renderUI({
    cur <- curseurs_a_afficher()
    # Dépendance voulue : une nouvelle génération (valeurs imposées par
    # le code) reconstruit les widgets sous leurs nouveaux noms.
    gen <- gen_curseurs()
    if (length(cur) == 0) return(NULL)
    div(class = "carte",
        h4("Curseurs"),
        div(class = "aide",
            "Déterminés automatiquement à partir des graphiques cochés : ",
            "seuls les indicateurs qui influencent réellement un graphique ",
            "affiché apparaissent ici."),
        tagList(lapply(cur, function(id) {
          div(class = "ind", bloc_curseur(id, gen))
        })))
  })
  
  # Les graphiques, a droite : plus de curseur attache individuellement,
  # seulement le nom et la couleur.
  output$lignes_simulation <- renderUI({
    # Dependance STRUCTURELLE uniquement : signature_indicateurs() ne
    # change pas quand une couleur change, donc ce bloc ne se
    # reconstruit pas pour ca. Les details (nom, couleur actuelle) sont
    # lus juste en dessous avec isolate(), pour l'affichage initial de
    # chaque ligne, sans jamais s'y abonner.
    sig <- signature_indicateurs()
    if (length(sig) == 0) return(NULL)
    ids_existants <- vapply(strsplit(sig, "\u0001"), function(x) x[1], character(1))
    
    ids <- graph_ids_actifs()
    ids <- ids[ids %in% ids_existants]
    if (length(ids) == 0) {
      return(div(class = "carte aide",
                 "Aucun indicateur à afficher ici.",
                 if (onglet_autorise(session_user$u, "indicateurs"))
                   paste0(" Ouvrir l'onglet Indicateurs et calculs et cocher la case ",
                          "« Simulation » de l'indicateur voulu dans le tableau.")
                 else
                   " Demander à un administrateur de choisir les indicateurs à simuler."))
    }
    
    inds <- isolate(indicateurs())
    tagList(lapply(ids, function(id) {
      ind <- Find(function(i) identical(i$id, id), inds)
      if (is.null(ind)) return(NULL)
      coul <- couleur_valide(ind$couleur)
      
      div(class = "ligne-sim",
          div(class = "reglages",
              fluidRow(
                column(8, div(style = "font-weight:600;padding-top:6px;", ind$nom)),
                # colourInput affiche déjà la couleur choisie dans son propre
                # rectangle : la "pastille" manuelle qui existait a côté du
                # champ texte n'a plus de raison d'être.
                column(4, colourpicker::colourInput(paste0("col_", id), "Couleur",
                                                    value = coul, width = "100%"))
              )
          ),
          plotly::plotlyOutput(paste0("graph_", id), height = "230px")
      )
    }))
  })
  
  # Un seul observateur pour tous les curseurs : ne jamais creer
  # d'observeEvent dans une boucle, on en fabriquerait un nouveau a
  # chaque passage.
  #
  # Les deux branches sont INDEPENDANTES : chacune compare son propre
  # widget a la valeur officielle. Conditionner la branche du curseur a
  # l'absence de valeur dans la cellule la rendrait inatteignable, la
  # cellule etant toujours renseignee.
  observe({
    p <- pilotes()
    if (length(p) == 0) return()
    bp <- bases_pilotes()
    inds <- indicateurs()
    # Seuls les widgets de la génération COURANTE sont lus : juste après
    # un changement de génération, ils n'existent pas encore côté
    # navigateur, input[[...]] vaut NULL et rien n'est écrasé.
    gen <- gen_curseurs()
    vals <- isolate(rv$valeurs)
    change <- FALSE

    for (id in p) {
      ref <- as.numeric(bp[[id]])
      if (is.null(ref) || !is.finite(ref)) ref <- 0
      b <- borne_curseur(ref)
      ind <- Find(function(i) identical(i$id, id), inds)
      pas <- pas_curseur(if (is.null(ind)) NA else ind$curseur_pas, b)

      n <- input[[id_num(id, gen)]]
      s <- input[[id_sld(id, gen)]]
      courant <- vals[[id]]
      if (is.null(courant)) next

      n_ok <- !is.null(n) && is.finite(n)

      # La glissière n'est prise en compte que si elle a bougé d'au moins
      # un demi-cran : en dessous, ce n'est que son propre arrondi au pas
      # (voir mouvement_curseur, Moteur_V4.R). La cellule de saisie, elle,
      # n'arrondit rien : la moindre différence est un vrai geste.
      if (mouvement_curseur(s, courant, pas)) {
        vals[[id]] <- s
        change <- TRUE
        updateNumericInput(session, id_num(id, gen), value = s)

      } else if (n_ok && abs(n - courant) > 1e-9) {
        # Un numericInput n'a aucun garde-fou côté serveur, et attend
        # le POINT comme separateur decimal.
        nc <- min(max(n, 0), b)
        vals[[id]] <- nc
        change <- TRUE
        if (abs(nc - n) > 1e-9) {
          updateNumericInput(session, id_num(id, gen), value = nc)
        }
        updateSliderInput(session, id_sld(id, gen), value = nc)
      }
    }
    
    if (change) rv$valeurs <- vals
  })
  
  # Un seul observateur pour tous les réglages de couleur.
  #
  # indicateurs() est lue SANS isolate ici, volontairement : sans cela,
  # l'observateur ne s'abonnerait qu'aux col_<id> presents lors de sa
  # toute première execution - souvent zero, sur une année tout juste
  # ouverte - et ne remarquerait jamais qu'un colourInput est apparu
  # pour un indicateur créé ensuite. En la lisant normalement, chaque
  # nouvel indicateur (donc chaque nouveau colourInput) est capte des
  # qu'il apparait, exactement comme le fait déjà l'observateur des
  # curseurs avec pilotes().
  #
  # Cela crée une ré-exécution supplémentaire quand CET observateur
  # écrit lui-même rv$config (puisqu'il vient de faire changer
  # indicateurs()) : sans conséquence, puisqu'a ce second passage
  # chaque couleur relue est déjà identique a celle qui vient d'être
  # écrite, "change" reste FALSE, et rien ne se réécrit une seconde
  # fois - la boucle s'arrete d'elle-même.
  observe({
    inds <- indicateurs()
    if (length(inds) == 0) return()
    change <- FALSE
    
    for (k in seq_along(inds)) {
      id <- inds[[k]]$id
      cc <- input[[paste0("col_", id)]]
      if (!is.null(cc)) {
        cv <- couleur_valide(cc, couleur_valide(inds[[k]]$couleur))
        if (!identical(cv, inds[[k]]$couleur)) {
          inds[[k]]$couleur <- cv
          change <- TRUE
        }
      }
    }
    
    if (change) rv$config <- inds
  })
  
  # Plus besoin d'updateSliderInput un par un : la nouvelle génération
  # reconstruit les curseurs directement à leur valeur de base.
  observeEvent(input$btn_base, {
    imposer_valeurs(bases_pilotes())
  })
  
  observe({
    inds <- indicateurs()
    ids  <- graph_ids_actifs()
    ids  <- ids[ids %in% vapply(inds, function(i) i$id, character(1))]
    
    # On n'assigne que les graphiques pas encore créés : réassigner un
    # output existant casserait sa liaison reactive.
    nouveaux <- setdiff(ids, isolate(graphs_faits$ids))
    
    for (id in nouveaux) {
      # local() crée une portée propre à chaque tour, donc un mon_id
      # distinct. Sans lui, la variable id serait partagee et tous les
      # graphiques afficheraient le dernier indicateur coché.
      local({
        mon_id <- id
        
        output[[paste0("graph_", mon_id)]] <- plotly::renderPlotly({
          ind <- Find(function(i) identical(i$id, mon_id), indicateurs())
          if (is.null(ind)) return(plotly::plotly_empty())
          
          # Recalculé à chaque mouvement de curseur : c'est ici que
          # plot_ly() direct fait gagner le plus (voir plus haut).
          plotly_barres_simulation(ind$nom,
                                   ref  = as.numeric(reference()[[mon_id]]),
                                   val  = as.numeric(resultats()[[mon_id]]),
                                   coul = couleur_valide(ind$couleur))
        })
        
        # Shiny met en veille les sorties qu'il croit masquees, et un
        # plotlyOutput créé dynamiquement dans un renderUI tombe dans ce
        # cas. Une sortie suspendue ne se recalcule JAMAIS, sans aucun
        # message : c'est ce qui empechait les graphiques de suivre les
        # curseurs.
        outputOptions(output, paste0("graph_", mon_id),
                      suspendWhenHidden = FALSE)
      })
    }
    
    # On ne garde en memoire que les graphiques encore affiches : si
    # l'utilisateur décoche puis recoche, le conteneur est recréé et il
    # faut lui reassigner sa fonction de rendu.
    graphs_faits$ids <- intersect(c(isolate(graphs_faits$ids), nouveaux), ids)
  })
  
  
  ## ---- 5. Le tableau des indicateurs ------------------------------ ##
  
  colonnes_vides <- function() {
    data.frame(Code = character(0), "Libelle" = character(0),
               Nature = character(0), Formule = character(0),
               Base = character(0), "Simule" = character(0),
               Simulation = character(0), Evolution = character(0),
               stringsAsFactors = FALSE, check.names = FALSE) -> df
    names(df) <- c("Code", "Libellé", "Nature", "Formule", "Base", "Simulé",
                   "Simulation", "Évolution")
    df
  }
  
  # Une case a cocher HTML brute par cellule, plutot qu'un widget Shiny :
  # un checkboxInput par ligne x par colonne serait des dizaines de
  # sorties a maintenir individuellement. onclick envoie directement
  # l'id de l'indicateur, la colonne touchee et le nouvel état -
  # event.stopPropagation() empeche le clic de aussi selectionner la
  # ligne (le tableau utilise déjà la selection de ligne pour
  # Modifier/Supprimer).
  case_a_cocher <- function(id, colonne, coche) {
    sprintf(
      paste0('<input type="checkbox" %s onclick="event.stopPropagation(); ',
             'Shiny.setInputValue(\'tbl_ind_case\', {id: \'%s\', colonne: \'%s\', ',
             'coche: this.checked, nonce: Math.random()}, {priority: \'event\'});">'),
      if (isTRUE(coche)) "checked" else "", id, colonne)
  }
  
  donnees_tbl_indicateurs <- reactive({
    inds <- indicateurs()
    if (length(inds) == 0) return(colonnes_vides())
    v   <- resultats()
    ref <- reference()
    df <- data.frame(
      Code    = vapply(inds, function(i) i$id,  character(1)),
      Libelle = vapply(inds, function(i) i$nom, character(1)),
      Nature  = vapply(inds, function(i) {
        if (identical(i$type, "saisie")) "Mesure"
        else if (isTRUE(i$pilotable)) "Calculé (piloté)"
        else "Calculé"
      }, character(1)),
      Formule = vapply(inds, formule_texte, character(1)),
      Base    = vapply(inds, function(i) fmt(as.numeric(ref[[i$id]])), character(1)),
      Simule  = vapply(inds, function(i) fmt(as.numeric(v[[i$id]])),   character(1)),
      Simulation = vapply(inds, function(i)
        case_a_cocher(i$id, "simulation", i$graphe_simulation), character(1)),
      Evolution  = vapply(inds, function(i)
        case_a_cocher(i$id, "evolution", i$graphe_evolution), character(1)),
      stringsAsFactors = FALSE, check.names = FALSE)
    names(df) <- c("Code", "Libellé", "Nature", "Formule", "Base", "Simulé",
                   "Simulation", "Évolution")
    df
  })
  
  # Rendu initial une seule fois (signature_indicateurs : ne se
  # reconstruit que si un indicateur apparait, disparait ou est
  # renomme). Les valeurs qui changent plus souvent (Base, Simule,
  # et l'état des cases) sont ensuite poussees par dataTableProxy, plus
  # bas : reconstruire tout le tableau a chaque clic sur une case
  # detruirait et recreerait toutes les autres, avec un clignotement
  # visible et le risque de perdre un clic en cours.
  output$tbl_indicateurs <- DT::renderDT({
    signature_indicateurs()
    isolate(donnees_tbl_indicateurs())
  }, rownames = FALSE, selection = "single", escape = -c(7, 8),
  options = list(dom = "t", paging = FALSE, ordering = FALSE,
                 columnDefs = list(list(className = "dt-right", targets = 4:5),
                                   list(className = "dt-center", targets = 6:7))))
  
  proxy_tbl_indicateurs <- DT::dataTableProxy("tbl_indicateurs")
  observe({
    DT::replaceData(proxy_tbl_indicateurs, donnees_tbl_indicateurs(),
                    resetPaging = FALSE, rownames = FALSE)
  })
  
  # ignoreNULL = FALSE inutile ici : chaque clic envoie toujours un
  # objet complet (id, colonne, coche), jamais NULL.
  observeEvent(input$tbl_ind_case, {
    info <- input$tbl_ind_case
    cfg <- rv$config
    for (k in seq_along(cfg)) {
      if (identical(cfg[[k]]$id, info$id)) {
        if (identical(info$colonne, "simulation")) {
          cfg[[k]]$graphe_simulation <- isTRUE(info$coche)
        } else if (identical(info$colonne, "evolution")) {
          cfg[[k]]$graphe_evolution <- isTRUE(info$coche)
        }
      }
    }
    rv$config <- cfg
  })
  
  ligne <- reactive({
    s <- input$tbl_indicateurs_rows_selected
    if (is.null(s) || length(s) != 1) NULL else s[1]
  })
  
  
  ## ---- 6. Le formulaire : chaîne de termes ------------------------ ##
  
  # Les operandes proposes dans chaque terme : tous les autres
  # indicateurs, celui en cours de modification excepte (pour qu'il ne
  # puisse pas se referencer lui-même).
  ch_operandes <- reactive({
    autres <- Filter(function(i) is.null(rv$edit_id) || !identical(i$id, rv$edit_id),
                     indicateurs())
    stats::setNames(vapply(autres, function(i) i$id, character(1)),
                    vapply(autres, function(i) i$nom, character(1)))
  })
  
  # Relit l'état actuel des n premiers termes depuis les widgets du
  # formulaire. Utilisee a la fois par l'apercu, par Ajouter/Retirer un
  # terme (pour ne pas perdre ce qui est déjà saisi) et par
  # l'enregistrement final.
  lire_etat_termes <- function(n) {
    termes <- lapply(seq_len(n), function(k) {
      genre <- input[[paste0("frm_genre_", k)]]
      if (is.null(genre)) genre <- "indicateur"
      if (identical(genre, "constante")) {
        list(genre = "constante", valeur = nb(input[[paste0("frm_terme_val_", k)]], 1))
      } else {
        list(genre = "indicateur", id = input[[paste0("frm_terme_ind_", k)]])
      }
    })
    ops <- if (n >= 2) vapply(seq_len(n - 1), function(k) {
      o <- input[[paste0("frm_op_", k)]]
      if (is.null(o)) "add" else o
    }, character(1)) else character(0)
    list(termes = termes, ops = ops)
  }
  
  output$termes_ui <- renderUI({
    termes <- rv$termes_edit
    ops    <- rv$ops_edit
    if (is.null(termes) || length(termes) == 0) return(NULL)
    ch <- ch_operandes()
    
    lignes <- list()
    for (k in seq_along(termes)) {
      if (k > 1) {
        lignes[[length(lignes) + 1]] <- selectInput(
          paste0("frm_op_", k - 1), NULL, choices = OPERATIONS,
          selected = if (length(ops) >= k - 1) ops[k - 1] else "add",
          width = "100px")
      }
      genre_id <- paste0("frm_genre_", k)
      lignes[[length(lignes) + 1]] <- fluidRow(
        column(4, selectInput(genre_id, NULL,
                              choices = c("Indicateur" = "indicateur",
                                          "Valeur fixe" = "constante"),
                              selected = termes[[k]]$genre)),
        column(6,
               # ATTENTION : ces conditions sont du JavaScript, pas du R.
               # input.<id> avec un POINT, et == avec deux signes égal.
               conditionalPanel(condition = sprintf("input.%s == 'indicateur'", genre_id),
                                if (length(ch) == 0)
                                  div(class = "aide", "Aucun autre indicateur disponible.")
                                else
                                  selectInput(paste0("frm_terme_ind_", k), NULL, choices = ch,
                                              selected = if (identical(termes[[k]]$genre, "indicateur"))
                                                termes[[k]]$id else NULL)),
               conditionalPanel(condition = sprintf("input.%s == 'constante'", genre_id),
                                numericInput(paste0("frm_terme_val_", k), NULL,
                                             value = if (identical(termes[[k]]$genre, "constante"))
                                               termes[[k]]$valeur else 1,
                                             step = 0.01))
        )
      )
    }
    tagList(lignes)
  })
  
  observeEvent(input$frm_ajouter_terme, {
    n <- length(rv$termes_edit)
    etat <- lire_etat_termes(n)
    etat$termes[[n + 1]] <- list(genre = "indicateur", id = NULL)
    etat$ops <- c(etat$ops, "add")
    rv$termes_edit <- etat$termes
    rv$ops_edit    <- etat$ops
  })
  
  observeEvent(input$frm_retirer_terme, {
    n <- length(rv$termes_edit)
    if (n <= 2) {
      showNotification("Un calcul a besoin d'au moins deux termes.", type = "warning")
      return()
    }
    etat <- lire_etat_termes(n)
    etat$termes[[n]] <- NULL
    etat$ops <- etat$ops[-length(etat$ops)]
    rv$termes_edit <- etat$termes
    rv$ops_edit    <- etat$ops
  })
  
  formulaire <- function(ind = NULL) {
    # Visible seulement quand l'indicateur va reellement avoir un
    # curseur : une mesure non décochée, ou un calcul pilotable. Sans
    # ca, regler la glissiere ou le pas d'un indicateur qui n'affichera
    # jamais de curseur n'aurait aucun sens.
    condition_curseur <- paste0(
      "(input.frm_type == 'saisie' && input.frm_curseur_actif) || ",
      "(input.frm_type == 'calcule' && input.frm_pilotable)")
    
    modalDialog(
      title = if (is.null(ind)) "Ajouter un indicateur" else paste("Modifier", ind$id),
      size = "l", easyClose = FALSE,
      tabsetPanel(
        tabPanel("Définition", br(),
                 fluidRow(
                   column(6,
                          textInput("frm_id", "Code (une lettre puis lettres, chiffres ou _)",
                                    value = if (is.null(ind)) "" else ind$id),
                          textInput("frm_nom", "Libellé affiché",
                                    value = if (is.null(ind)) "" else ind$nom),
                          radioButtons("frm_type", "Nature",
                                       choices = c("Mesure (valeur saisie)" = "saisie",
                                                   "Calculé à partir d'autres indicateurs" = "calcule"),
                                       selected = if (!is.null(ind) && identical(ind$type, "calcule"))
                                         "calcule" else "saisie")
                   ),
                   column(6,
                          conditionalPanel(condition = "input.frm_type == 'saisie'",
                                           numericInput("frm_valeur", "Valeur de base (situation observée)",
                                                        value = if (is.null(ind) || is.null(ind$valeur)) 0
                                                        else ind$valeur,
                                                        step = 0.01),
                                           div(class = "aide",
                                               "C'est la valeur de référence : la barre claire du graphique. ",
                                               "Le curseur fera varier la simulation autour d'elle. ",
                                               "Utiliser le POINT comme séparateur décimal, pas la virgule.")
                          ),
                          conditionalPanel(condition = "input.frm_type == 'calcule'",
                                           div(class = "aide",
                                               "Construire la formule terme par terme. Elle se calcule de ",
                                               "gauche à droite, sans priorité entre les opérations - comme ",
                                               "une calculatrice de poche. Pour imposer une priorité, créer ",
                                               "un indicateur intermédiaire et le réutiliser comme terme ici."),
                                           uiOutput("termes_ui"),
                                           fluidRow(
                                             column(6, actionButton("frm_ajouter_terme", "+ Ajouter un terme",
                                                                    class = "btn-default btn-sm", width = "100%")),
                                             column(6, actionButton("frm_retirer_terme", "- Retirer le dernier terme",
                                                                    class = "btn-default btn-sm", width = "100%"))
                                           ), br(),
                                           div(class = "formule", textOutput("apercu", inline = TRUE)),
                                           div(class = "formule", style = "color:#4A5F70;",
                                               textOutput("apercu_lib", inline = TRUE))
                          )
                   )
                 )
        ),
        tabPanel("Affichage", br(),
                 fluidRow(
                   column(8,
                          conditionalPanel(condition = "input.frm_type == 'saisie'",
                                           checkboxInput("frm_curseur_actif",
                                                         "Cette mesure a un curseur",
                                                         value = !is.null(ind) && !isFALSE(ind$curseur_actif)),
                                           div(class = "aide",
                                               "Décocher pour une mesure qui ne sert qu'à des formules et n'a ",
                                               "pas besoin d'être ajustée elle-même dans la simulation.")
                          ),
                          conditionalPanel(condition = "input.frm_type == 'calcule'",
                                           checkboxInput("frm_pilotable",
                                                         "Piloter cet indicateur avec son propre curseur",
                                                         value = !is.null(ind) && isTRUE(ind$pilotable)),
                                           div(class = "aide",
                                               "Attention : un indicateur piloté prend la valeur de son ",
                                               "curseur, et sa formule n'est plus appliquée à la ",
                                               "simulation. Elle reste utilisée pour calculer sa valeur ",
                                               "de base, donc la barre claire du graphique.")
                          ),
                          br(),
                          conditionalPanel(condition = condition_curseur,
                                           checkboxInput("frm_curseur_slider",
                                                         "Afficher la glissière (sinon, cellule de saisie seule)",
                                                         value = !is.null(ind) && !isFALSE(ind$curseur_slider)),
                                           numericInput("frm_curseur_pas",
                                                        "Pas du curseur (vide = automatique)",
                                                        value = if (is.null(ind) || is.null(ind$curseur_pas) ||
                                                                    is.na(ind$curseur_pas)) NA else ind$curseur_pas,
                                                        min = 0.01, max = 1000, step = 0.01),
                                           div(class = "aide",
                                               "Le pas doit rester entre 0,01 et 1000. Laisser le champ vide ",
                                               "pour revenir au calcul automatique, adapté à l'ordre de ",
                                               "grandeur de la mesure."))
                   )
                 )
        )
      ),
      footer = tagList(
        modalButton("Annuler"),
        actionButton("frm_valider", "Enregistrer", class = "btn-primary")
      )
    )
  }
  
  output$apercu <- renderText({
    req(input$frm_type)
    if (!identical(input$frm_type, "calcule")) return("")
    n <- length(rv$termes_edit)
    if (is.null(n) || n < 2) return("")
    etat <- lire_etat_termes(n)
    id <- if (is.null(input$frm_id) || !nzchar(input$frm_id)) "?" else input$frm_id
    morceaux <- vapply(etat$termes, function(t)
      if (identical(t$genre, "constante")) format(nb(t$valeur, 0))
      else { x <- t$id; if (is.null(x) || !nzchar(x)) "?" else x }, character(1))
    txt <- morceaux[1]
    for (k in seq_along(etat$ops)) {
      op <- names(OPERATIONS)[match(etat$ops[k], OPERATIONS)]
      txt <- paste(txt, op, morceaux[k + 1])
    }
    paste(id, "=", txt)
  })
  
  output$apercu_lib <- renderText({
    req(input$frm_type)
    if (!identical(input$frm_type, "calcule")) return("")
    n <- length(rv$termes_edit)
    if (is.null(n) || n < 2) return("")
    etat <- lire_etat_termes(n)
    nom_de <- function(id) {
      if (is.null(id) || !nzchar(id)) return("?")
      for (i in indicateurs()) if (identical(i$id, id)) return(i$nom)
      "?"
    }
    nom <- if (is.null(input$frm_nom) || !nzchar(input$frm_nom)) "?" else input$frm_nom
    morceaux <- vapply(etat$termes, function(t)
      if (identical(t$genre, "constante")) format(nb(t$valeur, 0)) else nom_de(t$id),
      character(1))
    txt <- morceaux[1]
    for (k in seq_along(etat$ops)) {
      op <- names(OPERATIONS)[match(etat$ops[k], OPERATIONS)]
      txt <- paste(txt, op, morceaux[k + 1])
    }
    paste(nom, "=", txt)
  })
  
  observeEvent(input$btn_ajouter, {
    rv$edit_id <- NULL
    rv$termes_edit <- list(list(genre = "indicateur", id = NULL),
                           list(genre = "indicateur", id = NULL))
    rv$ops_edit <- "add"
    showModal(formulaire(NULL))
  })
  
  observeEvent(input$btn_modifier, {
    i <- ligne()
    if (is.null(i)) {
      showNotification("Selectionne d'abord une ligne du tableau.", type = "warning")
      return()
    }
    ind <- indicateurs()[[i]]
    rv$edit_id <- ind$id
    if (identical(ind$type, "calcule")) {
      rv$termes_edit <- ind$termes
      rv$ops_edit    <- ind$operations
    } else {
      rv$termes_edit <- list(list(genre = "indicateur", id = NULL),
                             list(genre = "indicateur", id = NULL))
      rv$ops_edit <- "add"
    }
    showModal(formulaire(ind))
  })
  
  ## ---- 7. Enregistrer un indicateur ------------------------------- ##
  
  observeEvent(input$frm_valider, {
    # Un bouton place dans une fenetre modale est recree a chaque
    # ouverture et son compteur repart de zero. Ce passage est vu comme
    # un changement, donc l'observateur se declencherait tout seul sans
    # ce garde-fou. Symptome sans lui : un enregistrement fantome a la
    # deuxieme ouverture du formulaire.
    if (is.null(input$frm_valider) || input$frm_valider < 1) return()
    
    id  <- trimws(as.character(input$frm_id))
    nom <- trimws(as.character(input$frm_nom))
    
    if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", id)) {
      showNotification("Code invalide : une lettre d'abord, puis lettres, chiffres ou _.",
                       type = "error")
      return()
    }
    if (!nzchar(nom)) {
      showNotification("Le libellé est obligatoire.", type = "error")
      return()
    }
    
    inds   <- indicateurs()
    ids    <- vapply(inds, function(i) i$id, character(1))
    ancien <- rv$edit_id
    
    if (id %in% ids && !identical(id, ancien)) {
      showNotification(paste0("Le code ", id, " est déjà utilisé."), type = "error")
      return()
    }
    
    # Réglages d'affichage de l'indicateur en cours de modification :
    # on les récupère pour ne pas les perdre en le reconstruisant.
    coul_ancienne <- "#17548C"
    sim_ancien    <- FALSE
    evo_ancien    <- FALSE
    if (!is.null(ancien)) {
      for (x in inds) {
        if (identical(x$id, ancien)) {
          coul_ancienne <- couleur_valide(x$couleur)
          sim_ancien    <- isTRUE(x$graphe_simulation)
          evo_ancien    <- isTRUE(x$graphe_evolution)
        }
      }
    }

    # Ces deux réglages se pilotent desormais depuis les cases a cocher
    # directement dans le tableau des indicateurs (colonnes Simulation
    # et Evolution), plus depuis ce formulaire : on garde donc
    # simplement la valeur déjà en place - FALSE pour un tout nouvel
    # indicateur, comme partout ailleurs dans l'outil.
    afficher_simulation <- sim_ancien
    afficher_evolution  <- evo_ancien
    
    # Le champ n'impose ses bornes (0,01 a 1000) que côté navigateur :
    # on les revalide ici, et un champ laisse vide (NA) redonne le
    # calcul automatique plutot qu'une erreur.
    pas_saisi <- suppressWarnings(as.numeric(input$frm_curseur_pas))
    pas_final <- if (is.finite(pas_saisi)) min(max(pas_saisi, 0.01), 1000) else NA_real_
    glissiere_active <- isTRUE(input$frm_curseur_slider)
    
    if (identical(input$frm_type, "saisie")) {
      nouveau <- mesure(id, nom, nb(input$frm_valeur, 0),
                        couleur = coul_ancienne,
                        graphe_simulation = afficher_simulation,
                        graphe_evolution = afficher_evolution,
                        curseur_actif = isTRUE(input$frm_curseur_actif),
                        curseur_slider = glissiere_active,
                        curseur_pas = pas_final)
    } else {
      n <- length(rv$termes_edit)
      etat <- lire_etat_termes(n)
      for (t in etat$termes) {
        if (identical(t$genre, "indicateur")) {
          if (is.null(t$id) || !nzchar(t$id)) {
            showNotification("Choisir un indicateur pour chaque terme, ou passer en valeur fixe.",
                             type = "error")
            return()
          }
          if (identical(t$id, id)) {
            showNotification("Un indicateur ne peut pas se référencer lui-même.",
                             type = "error")
            return()
          }
        }
      }
      nouveau <- calcul(id, nom, etat$termes, etat$ops,
                        couleur   = coul_ancienne,
                        pilotable = isTRUE(input$frm_pilotable),
                        graphe_simulation = afficher_simulation,
                        graphe_evolution  = afficher_evolution,
                        curseur_slider = glissiere_active,
                        curseur_pas = pas_final)
    }
    
    ancienne_base <- NULL
    if (!is.null(ancien)) {
      for (x in inds) {
        if (identical(x$id, ancien) && identical(x$type, "saisie")) {
          ancienne_base <- x$valeur
        }
      }
    }
    
    pos <- which(ids == ancien)
    if (length(pos) == 1) inds[[pos]] <- nouveau
    else inds[[length(inds) + 1]] <- nouveau
    
    # Si le code a change, on repercute dans les formules qui pointaient
    # sur l'ancien, sinon elles designeraient un indicateur disparu.
    if (!is.null(ancien) && !identical(ancien, id)) {
      for (k in seq_along(inds)) {
        if (identical(inds[[k]]$type, "calcule")) {
          inds[[k]]$termes <- lapply(inds[[k]]$termes, function(t) {
            if (identical(t$genre, "indicateur") && identical(t$id, ancien)) t$id <- id
            t
          })
        }
      }
    }
    
    vals <- rv$valeurs
    ancienne_valeur <- if (!is.null(ancien)) vals[[ancien]] else NULL
    if (!is.null(ancien)) vals[[ancien]] <- NULL
    
    if (identical(nouveau$type, "saisie")) {
      # Si la valeur de base a change, la simulation se recale dessus :
      # sinon le curseur resterait sur une valeur sans rapport avec la
      # nouvelle référence.
      if (is.null(ancienne_base) ||
          !isTRUE(all.equal(ancienne_base, nouveau$valeur))) {
        vals[[id]] <- nouveau$valeur
      } else {
        vals[[id]] <- if (is.null(ancienne_valeur)) nouveau$valeur else ancienne_valeur
      }
    } else if (isTRUE(nouveau$pilotable) && !is.null(ancienne_valeur)) {
      # Un calcul déjà pilote garde la position de son curseur. S'il
      # vient de le devenir, l'observateur d'alignement l'initialisera
      # a sa valeur de base calculee.
      vals[[id]] <- ancienne_valeur
    }
    
    imposer_valeurs(vals)
    rv$config  <- inds        # cette ligne redessine toute l'interface
    rv$edit_id <- NULL
    removeModal()
  })
  
  
  ## ---- 8. Supprimer ------------------------------------------------ ##
  
  observeEvent(input$btn_supprimer, {
    i <- ligne()
    if (is.null(i)) {
      showNotification("Selectionne d'abord une ligne du tableau.", type = "warning")
      return()
    }
    inds  <- indicateurs()
    cible <- inds[[i]]
    
    dep <- dependances(cible$id, inds)
    if (length(dep) > 0) {
      showModal(modalDialog(
        title = "Suppression impossible",
        p(paste0("L'indicateur ", cible$id, " est utilise dans la formule de : ",
                 paste(dep, collapse = ", "), ".")),
        p("Modifie d'abord ces formules, puis reessaie."),
        footer = modalButton("Fermer"), easyClose = TRUE))
      return()
    }
    
    vals <- rv$valeurs
    vals[[cible$id]] <- NULL
    inds[[i]] <- NULL
    rv$valeurs <- vals
    rv$config  <- inds
  })
  
  
  
  
  ## ---- Alimenter les indicateurs par collage ou fichier ----------- ##
  
  rv_import <- reactiveValues(lignes = NULL, rapport = NULL)
  
  # Le formulaire de saisie : stable, ne depend que du verrouillage.
  # Il ne se reconstruit jamais pendant que l'utilisateur colle ou
  # choisit un fichier - sinon valider le collage detruirait le
  # textAreaInput en cours de saisie, comme le faisait la reconstruction
  # complète des cases a cocher dans une version anterieure de l'outil.
  output$carte_import_base <- renderUI({
    if (!modifiable()) {
      return(div(class = "carte", h4("Alimenter les indicateurs"),
                 div(class = "verrou", "Année verrouillée : l'import est désactivé.")))
    }
    div(class = "carte",
        h4("Alimenter les indicateurs"),
        div(class = "aide",
            "Coller deux colonnes depuis Calc ou Excel (libellé, valeur), ou ",
            "charger un fichier .ods avec des colonnes nommées Libellé et ",
            "Valeur. Un aperçu s'affiche avant toute modification - rien ",
            "n'est appliqué sans validation."),
        radioButtons("import_source", NULL,
                     choices = c("Coller des valeurs" = "coller",
                                 "Charger un fichier .ods" = "fichier"),
                     inline = TRUE),
        conditionalPanel(
          condition = "input.import_source == 'coller'",
          textAreaInput("import_texte",
                        "Libellé [tabulation] Valeur, une ligne par indicateur",
                        rows = 6, width = "100%"),
          actionButton("import_analyser_texte", "Analyser",
                       class = "btn-default btn-sm")),
        conditionalPanel(
          condition = "input.import_source == 'fichier'",
          fileInput("import_fichier", "Fichier .ods", accept = ".ods"),
          selectInput("import_feuille", "Feuille", choices = NULL, width = "100%",
                      selectize = FALSE),
          actionButton("import_analyser_fichier", "Analyser cette feuille",
                       class = "btn-default btn-sm")))
  })
  
  # L'apercu : seul ce bloc se reconstruit quand un rapport est pret.
  output$carte_import_apercu <- renderUI({
    r <- rv_import$rapport
    if (is.null(r) || nrow(r) == 0) return(NULL)
    div(class = "carte",
        uiOutput("resume_import"),
        checkboxInput("import_creer_nouveaux",
                      "Créer les nouvelles mesures proposées", value = TRUE),
        DT::DTOutput("tbl_import"),
        br(),
        actionButton("import_appliquer", "Appliquer l'import",
                     class = "btn-primary btn-sm"),
        actionButton("import_annuler_apercu", "Annuler l'aperçu",
                     class = "btn-default btn-sm"))
  })
  
  output$resume_import <- renderUI({
    r <- rv_import$rapport
    if (is.null(r)) return(NULL)
    div(class = "aide", strong(paste0(
      sum(r$statut == "correspond"), " correspondance(s), ",
      sum(r$statut == "nouveau"), " nouvelle(s) mesure(s) proposée(s), ",
      sum(r$statut == "ignore"), " ligne(s) ignorée(s).")))
  })
  
  # Le rapport a une COLONNE PAR NATURE ("contenu" porte soit un
  # nombre soit une formule, "type" dit laquelle) : le tableau doit
  # donc distinguer explicitement une mesure d'un calcul, plutot que de
  # tout etiqueter "nouvelle mesure" comme le faisait une version
  # anterieure de ce rendu, restee en retard sur le module Import.
  output$tbl_import <- DT::renderDT({
    r <- rv_import$rapport
    entetes_import <- c("Libellé", "Code", "Nature", "Définition",
                        "Statut", "Détail")
    vide <- data.frame(Libelle = character(0), Code = character(0),
                       Nature = character(0), Definition = character(0),
                       Statut = character(0), Detail = character(0),
                       stringsAsFactors = FALSE, check.names = FALSE)
    names(vide) <- entetes_import
    if (is.null(r) || nrow(r) == 0) return(vide)
    lib_statut <- c(correspond = "Mise à jour", nouveau = "Nouvel indicateur",
                    ignore = "Ignorée")
    df <- data.frame(
      Libelle = r$libelle,
      Code = ifelse(!is.na(r$id), r$id,
                    ifelse(!is.na(r$id_propose), r$id_propose, "--")),
      Nature = ifelse(is.na(r$type), "--",
                      ifelse(r$type == "saisie", "Mesure", "Calculé")),
      Definition = ifelse(!is.na(r$type) & r$type == "calcule", r$contenu,
                          vapply(r$valeur, function(x)
                            if (is.finite(x)) fmt(x) else "--", character(1))),
      Statut = unname(lib_statut[r$statut]),
      Detail = ifelse(nzchar(r$raison), r$raison,
                      ifelse(r$statut == "correspond", paste("id existant :", r$id),
                             ifelse(r$statut == "nouveau", paste("code :", r$id_propose), ""))),
      stringsAsFactors = FALSE, check.names = FALSE)
    names(df) <- entetes_import
    df
  }, rownames = FALSE, selection = "none",
  options = list(dom = "t", paging = FALSE, ordering = FALSE))
  
  observeEvent(input$import_analyser_texte, {
    lignes <- parser_collage(input$import_texte)
    if (nrow(lignes) == 0) {
      showNotification("Rien à analyser : coller du texte d'abord.",
                       type = "warning")
      return()
    }
    rv_import$lignes  <- lignes
    rv_import$rapport <- apparier_import(lignes, indicateurs())
  })
  
  observeEvent(input$import_fichier, {
    req(input$import_fichier)
    feuilles <- try(feuilles_ods(input$import_fichier$datapath), silent = TRUE)
    if (inherits(feuilles, "try-error")) {
      showNotification("Fichier illisible.", type = "error")
      return()
    }
    updateSelectInput(session, "import_feuille",
                      choices = feuilles, selected = feuilles[1])
  })
  
  observeEvent(input$import_analyser_fichier, {
    req(input$import_fichier, input$import_feuille)
    lignes <- try(lire_fichier_ods(input$import_fichier$datapath,
                                   input$import_feuille), silent = TRUE)
    if (inherits(lignes, "try-error")) {
      showNotification(conditionMessage(attr(lignes, "condition")),
                       type = "error", duration = 8)
      return()
    }
    if (nrow(lignes) == 0) {
      showNotification("Aucune ligne exploitable dans cette feuille.",
                       type = "warning")
      return()
    }
    rv_import$lignes  <- lignes
    rv_import$rapport <- apparier_import(lignes, indicateurs())
  })
  
  observeEvent(input$import_annuler_apercu, {
    rv_import$lignes  <- NULL
    rv_import$rapport <- NULL
  })
  
  observeEvent(input$import_appliquer, {
    req(rv_import$rapport)
    if (!modifiable()) {
      showNotification("Année verrouillée.", type = "error")
      return()
    }
    res <- appliquer_import(indicateurs(), rv_import$rapport,
                            creer_nouveaux = isTRUE(input$import_creer_nouveaux))
    
    # Les mesures MISES A JOUR recalent leur curseur sur la nouvelle
    # base, exactement comme le fait déjà la modification manuelle d'un
    # indicateur : sinon le curseur resterait sur une simulation sans
    # rapport avec les donnees qui viennent d'être importees. Les
    # mesures NOUVELLES, elles, sont déjà prises en charge par
    # l'observateur qui aligne rv$valeurs sur bases_pilotes().
    vals <- rv$valeurs
    maj_ids <- rv_import$rapport$id[rv_import$rapport$statut == "correspond"]
    for (id in maj_ids) {
      nouv <- Find(function(i) identical(i$id, id), res$indicateurs)
      if (!is.null(nouv)) vals[[id]] <- nouv$valeur
    }
    imposer_valeurs(vals)
    rv$config  <- res$indicateurs
    
    rv_import$lignes  <- NULL
    rv_import$rapport <- NULL
    
    showNotification(
      paste0(res$maj, " mise(s) à jour, ", res$crees, " créée(s), ",
             res$ignores, " ignorée(s)",
             if (res$non_crees > 0)
               paste0(", ", res$non_crees, " non créée(s) (case décochée)")
             else ""),
      type = "message", duration = 6)
  })
  
  
  ## ================================================================ ##
  ##  I. HISTORIQUE DU PARAMETRAGE, PAR PERIMETRE ET PAR ANNEE        ##
  ## ================================================================ ##
  
  # Le dossier des versions depend maintenant du périmètre et de
  # l'année. Le module Historique n'a pas eu a changer : il acceptait
  # déjà un dossier en parametre. C'est le benefice d'avoir garde ses
  # fonctions indépendantes de tout état global.
  dossier_versions <- reactive({
    req(nav$slug, nav$annee)
    chemin_versions(nav$slug, nav$annee)
  })
  
  modifie <- reactive(!identical(rv$config, rv$config_enregistree))
  
  output$etat_sauvegarde <- renderUI({
    if (!modifiable()) {
      return(div(class = "verrou",
                 "Année verrouillée : le paramétrage ne peut plus être ",
                 "modifié ni enregistré."))
    }
    if (length(indicateurs()) == 0 && length(rv$config_enregistree) == 0) {
      return(div(class = "aide",
                 "Rien à enregistrer pour l'instant : créer d'abord des ",
                 "indicateurs."))
    }
    if (modifie()) {
      div(class = "etat-modif",
          strong("Modifications non enregistrées."),
          " Elles seront perdues si tu quittes cette année sans enregistrer.")
    } else {
      div(class = "etat-ok", "Paramétrage à jour : rien à enregistrer.")
    }
  })
  
  versions <- reactive({
    req(nav$slug, nav$annee)
    rv$maj_versions      # dependance artificielle : le disque n'est pas
    lister_versions(dossier_versions())   # surveille par Shiny
  })
  
  output$tbl_versions <- DT::renderDT({
    l <- versions()
    if (nrow(l) == 0) {
      return(data.frame(Date = character(0), Auteur = character(0),
                        Description = character(0), Indicateurs = integer(0),
                        stringsAsFactors = FALSE, check.names = FALSE))
    }
    data.frame(
      Date        = l$date,
      Auteur      = l$auteur,
      Description = l$libelle,
      Indicateurs = l$nb,
      stringsAsFactors = FALSE, check.names = FALSE)
  }, rownames = FALSE, selection = "single",
  options = list(dom = "tp", pageLength = 10, ordering = FALSE))
  
  observeEvent(input$btn_enregistrer, {
    if (!modifiable()) {
      showNotification("Année verrouillée.", type = "error"); return()
    }
    if (length(indicateurs()) == 0) {
      showNotification("Créer au moins un indicateur avant d'enregistrer.",
                       type = "warning")
      return()
    }
    showModal(modalDialog(
      title = "Enregistrer une version",
      # Le libellé est obligatoire : une version sans description est
      # inexploitable dans six mois.
      textInput("libelle_version", "Qu'est-ce qui a changé ?",
                placeholder = "ex : actualisation des valeurs 2026"),
      div(class = "aide", textOutput("resume_modifs")),
      footer = tagList(modalButton("Annuler"),
                       actionButton("confirmer_enregistrement", "Enregistrer",
                                    class = "btn-primary")),
      easyClose = TRUE))
  })
  
  output$resume_modifs <- renderText({
    comparer_configs(rv$config_enregistree, rv$config)$resume
  })
  
  observeEvent(input$confirmer_enregistrement, {
    if (is.null(input$confirmer_enregistrement) ||
        input$confirmer_enregistrement < 1) return()
    lib <- trimws(as.character(input$libelle_version))
    if (!nzchar(lib)) {
      showNotification("Décrire brièvement ce qui a changé.", type = "error")
      return()
    }
    # enregistrer_annee refuse de lui-même si l'année est verrouillee :
    # le contrôle vit dans le module, pas seulement dans l'interface.
    res <- try(enregistrer_annee(nav$slug, nav$annee, rv$config, lib,
                                 auteur = auteur_courant()),
               silent = TRUE)
    if (inherits(res, "try-error")) {
      showNotification(conditionMessage(attr(res, "condition")),
                       type = "error", duration = 8)
      return()
    }
    rv$config_enregistree <- rv$config
    rv$maj_versions <- rv$maj_versions + 1
    removeModal()
    showNotification("Version enregistrée.", type = "message", duration = 4)
  })
  
  observeEvent(input$btn_restaurer, {
    s <- input$tbl_versions_rows_selected
    if (is.null(s) || length(s) != 1) {
      showNotification("Sélectionner d'abord une version.", type = "warning")
      return()
    }
    l <- versions()
    cible <- charger_version(l$fichier[s[1]])
    if (is.null(cible)) {
      showNotification("Version illisible.", type = "error"); return()
    }
    cmp <- comparer_configs(rv$config, cible)
    showModal(modalDialog(
      title = "Restaurer cette version",
      p(paste0("Version du ", l$date[s[1]],
               if (nzchar(l$libelle[s[1]])) paste0(" - ", l$libelle[s[1]])
               else "")),
      p(strong("Effet sur le paramétrage actuel :")),
      p(cmp$resume),
      if (!modifiable())
        div(class = "aide",
            "L'année est verrouillée : la version sera chargée à l'écran ",
            "pour consultation, mais rien ne sera enregistré."),
      footer = tagList(modalButton("Annuler"),
                       actionButton("confirmer_restauration", "Restaurer",
                                    class = "btn-primary")),
      easyClose = TRUE))
  })
  
  observeEvent(input$confirmer_restauration, {
    if (is.null(input$confirmer_restauration) ||
        input$confirmer_restauration < 1) return()
    s <- input$tbl_versions_rows_selected
    if (is.null(s) || length(s) != 1) { removeModal(); return() }
    l <- versions()
    cible <- charger_version(l$fichier[s[1]])
    if (is.null(cible)) { removeModal(); return() }
    
    # Restaurer crée une NOUVELLE version : l'historique ne perd rien,
    # et une restauration faite par erreur reste elle-même annulable.
    # Sur une année verrouillee, on charge sans enregistrer.
    if (modifiable()) {
      ok <- ecrire(enregistrer_annee(nav$slug, nav$annee, cible,
                                     paste0("restauration de la version du ", l$date[s[1]]),
                                     auteur = auteur_courant()))
      # Échec : la version restaurée s'affiche quand même, mais reste
      # marquée « non enregistrée », ce qui est la stricte vérité.
      if (ok) rv$config_enregistree <- cible
    }

    imposer_valeurs(valeurs_de_base(cible))
    rv$config       <- cible
    rv$maj_versions <- rv$maj_versions + 1
    removeModal()
    showNotification("Version restaurée.", type = "message", duration = 4)
  })
  
  observeEvent(input$btn_annuler, {
    if (!modifie()) {
      showNotification("Aucune modification à annuler.", type = "message")
      return()
    }
    showModal(modalDialog(
      title = "Annuler mes modifications",
      p("Le paramétrage reviendra à son dernier état enregistré."),
      p(comparer_configs(rv$config_enregistree, rv$config)$resume),
      footer = tagList(modalButton("Non"),
                       actionButton("confirmer_annulation", "Oui, annuler",
                                    class = "btn-danger")),
      easyClose = TRUE))
  })
  
  observeEvent(input$confirmer_annulation, {
    if (is.null(input$confirmer_annulation) ||
        input$confirmer_annulation < 1) return()
    rv$config  <- rv$config_enregistree
    imposer_valeurs(valeurs_de_base(rv$config_enregistree))
    removeModal()
  })
  
  
  ## ================================================================ ##
  ##  J. GESTION DES UTILISATEURS (ADMIN UNIQUEMENT)                  ##
  ## ================================================================ ##
  #
  #  Même rappel qu'ailleurs : ceci identifie, ca ne securise pas.
  #  L'écran lui-même n'est jamais expose a un chef de service - le
  #  lien qui y mene (dans la barre du haut) n'apparait que pour un
  #  admin, et nav$écran <- "utilisateurs" n'est jamais atteint
  #  autrement. Mais rien n'empeche quelqu'un de forcer l'URL ou l'état
  #  - encore une fois, l'identification n'est pas une sécurité.
  
  ecran_utilisateurs <- function() {
    tagList(
      div(class = "carte",
          h4("Utilisateurs"),
          div(class = "aide",
              "Un administrateur voit et modifie tout. Un chef de service ",
              "est limité à ses périmètres assignés, aux onglets qui lui ",
              "sont accordés, et ne peut modifier que la dernière année ",
              "existante de son périmètre."),
          br(),
          uiOutput("liste_utilisateurs")),
      div(class = "carte",
          actionButton("nav_ajout_utilisateur", "Ajouter un utilisateur",
                       class = "btn-primary btn-sm"))
    )
  }
  
  output$liste_utilisateurs <- renderUI({
    utilisateurs_version()
    liste <- charger_utilisateurs()
    if (length(liste) == 0) {
      return(div(class = "vide-nav", "Aucun utilisateur."))
    }
    tagList(lapply(liste, function(u) {
      perim_txt <- if (identical(u$role, "admin")) "tous les périmètres"
      else if (length(u$perimetres) == 0) "aucun périmètre assigné"
      else paste(u$perimetres, collapse = ", ")
      onglets_txt <- if (identical(u$role, "admin")) "tous les onglets"
      else if (length(u$onglets) == 0) "aucun onglet accessible"
      else paste(LIBELLES_ONGLETS[u$onglets], collapse = ", ")
      fluidRow(
        column(7, div(class = "tuile",
                      div(class = "tuile-titre", u$nom,
                          span(class = "badge-verrou",
                               style = paste0("background:", if (identical(u$role, "admin"))
                                 "#17548C;" else "#2C6E52;"),
                               if (identical(u$role, "admin")) "administrateur" else "chef de service")),
                      div(class = "tuile-sous", "identifiant : ", u$id, " - ", perim_txt),
                      div(class = "tuile-sous", "onglets : ", onglets_txt))),
        column(5, div(style = "padding-top:22px;",
                      tags$button(class = "btn btn-default btn-sm", type = "button",
                                  onclick = sprintf(
                                    "Shiny.setInputValue('modifier_utilisateur','%s',{priority:'event'});",
                                    u$id), "Modifier"),
                      tags$button(class = "btn btn-default btn-sm", type = "button",
                                  onclick = sprintf(
                                    "Shiny.setInputValue('reinitialiser_mdp','%s',{priority:'event'});",
                                    u$id), "Réinitialiser le mot de passe"),
                      tags$button(class = "btn btn-default btn-sm", type = "button",
                                  onclick = sprintf(
                                    "Shiny.setInputValue('supprimer_utilisateur','%s',{priority:'event'});",
                                    u$id), "Supprimer")))
      )
    }))
  })
  
  edition_utilisateur <- reactiveValues(id = NULL, id_a_supprimer = NULL, id_mdp = NULL)
  
  # Les libellés affiches pour chaque code d'onglet - un seul endroit a
  # changer si un onglet est un jour renomme a l'écran.
  LIBELLES_ONGLETS <- c(simulation = "Simulation", evolution = "Évolution",
                        indicateurs = "Indicateurs et calculs",
                        historique = "Historique", direction = "Vue Direction")
  
  formulaire_utilisateur <- function(titre, id_existant = NULL, nom_valeur = "",
                                     role_valeur = "chef",
                                     perimetres_valeur = character(0),
                                     onglets_valeur = c("simulation", "evolution")) {
    perims <- lister_perimetres(nav$ref)
    choix_perims <- if (nrow(perims) == 0) character(0)
    else stats::setNames(perims$slug, perims$libelle)
    
    modalDialog(
      title = titre, size = "m", easyClose = FALSE,
      if (is.null(id_existant))
        textInput("frm_util_id", "Identifiant de connexion", "")
      else
        textInput("frm_util_id", "Identifiant de connexion", value = id_existant),
      textInput("frm_util_nom", "Nom complet", value = nom_valeur),
      radioButtons("frm_util_role", "Rôle",
                   choices = c("Chef de service" = "chef", "Administrateur" = "admin"),
                   selected = role_valeur, inline = TRUE),
      if (is.null(id_existant))
        passwordInput("frm_util_mdp", "Mot de passe"),
      # Un admin voit toujours tout : ce réglage n'a de sens que pour
      # un chef de service, d'ou le conditionalPanel sur le role choisi
      # dans le formulaire lui-même, pas seulement sur le role déjà
      # enregistre.
      conditionalPanel(
        condition = "input.frm_util_role == 'chef'",
        checkboxGroupInput("frm_util_perimetres", "Périmètres autorisés",
                           choices = choix_perims, selected = perimetres_valeur),
        checkboxGroupInput("frm_util_onglets", "Onglets accessibles",
                           # LIBELLES_ONGLETS va du code vers le libellé
                           # (utile pour l'affichage sur les fiches) ;
                           # checkboxGroupInput a besoin de l'inverse -
                           # le libellé en nom, le code en valeur - d'ou
                           # ce retournement ici, plutot que de stocker
                           # deux versions du même dictionnaire.
                           choices = stats::setNames(names(LIBELLES_ONGLETS),
                                                     LIBELLES_ONGLETS),
                           selected = onglets_valeur, inline = TRUE)),
      footer = tagList(modalButton("Annuler"),
                       actionButton("frm_util_valider", "Enregistrer",
                                    class = "btn-primary")))
  }
  
  observeEvent(input$nav_ajout_utilisateur, {
    edition_utilisateur$id <- NULL
    showModal(formulaire_utilisateur("Ajouter un utilisateur"))
  })
  
  observeEvent(input$modifier_utilisateur, {
    u <- trouver(charger_utilisateurs(), input$modifier_utilisateur)
    if (is.null(u)) return()
    edition_utilisateur$id <- u$id
    showModal(formulaire_utilisateur(paste("Modifier :", u$nom), u$id, u$nom,
                                     u$role, u$perimetres, u$onglets))
  })
  
  observeEvent(input$frm_util_valider, {
    if (is.null(input$frm_util_valider) || input$frm_util_valider < 1) return()
    nom  <- trimws(input$frm_util_nom)
    role <- input$frm_util_role
    perims <- if (identical(role, "chef")) input$frm_util_perimetres else character(0)
    if (is.null(perims)) perims <- character(0)
    onglets <- if (identical(role, "chef")) input$frm_util_onglets else ONGLETS_VALIDES
    if (is.null(onglets)) onglets <- character(0)
    ancien_id <- edition_utilisateur$id
    
    action <- function() {
      liste <- charger_utilisateurs()
      if (is.null(ancien_id)) {
        id  <- trimws(input$frm_util_id)
        mdp <- input$frm_util_mdp
        liste <- ajouter_utilisateur(liste, id, nom, role, mdp, perims, onglets)
        libelle <- paste("ajout de", id)
      } else {
        liste <- renommer_utilisateur(liste, ancien_id, nom)
        liste <- changer_role(liste, ancien_id, role)
        liste <- changer_perimetres(liste, ancien_id, perims)
        liste <- changer_onglets(liste, ancien_id, onglets)
        # L'identifiant en dernier : les quatre lignes précédentes
        # retrouvent encore le compte par ancien_id, ce qui ne serait
        # plus vrai une fois le changement d'identifiant appliqué.
        nouvel_id <- trimws(input$frm_util_id)
        if (!identical(nouvel_id, ancien_id)) {
          liste <- changer_identifiant_utilisateur(liste, ancien_id, nouvel_id)
        }
        libelle <- paste("modification de", ancien_id)
      }
      enregistrer_utilisateurs(liste, libelle, session_user$u$id)
    }
    
    r <- try(action(), silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")), type = "error", duration = 8)
      return()
    }
    # Si l'admin vient de se renommer lui-même, sa propre session garde
    # sinon un identifiant qui n'existe plus dans le fichier des
    # comptes - inoffensif pour la duree de la session (les droits déjà
    # charges restent valables), mais une future reconnexion echouerait
    # avec l'ancien identifiant. Autant la garder synchronisee tout de
    # suite.
    if (!is.null(ancien_id) && identical(ancien_id, session_user$u$id)) {
      nouvel_id <- trimws(input$frm_util_id)
      if (!identical(nouvel_id, ancien_id)) session_user$u$id <- nouvel_id
    }
    utilisateurs_version(utilisateurs_version() + 1)
    edition_utilisateur$id <- NULL
    removeModal()
  })
  
  observeEvent(input$supprimer_utilisateur, {
    u <- trouver(charger_utilisateurs(), input$supprimer_utilisateur)
    if (is.null(u)) return()
    if (identical(u$id, session_user$u$id)) {
      showNotification("Impossible de supprimer ton propre compte.", type = "error")
      return()
    }
    edition_utilisateur$id_a_supprimer <- u$id
    showModal(modalDialog(
      title = "Confirmer la suppression",
      p(paste0("Supprimer le compte de ", u$nom, " (", u$id, ") ?")),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_suppression_utilisateur", "Supprimer",
                                    class = "btn-danger")),
      easyClose = TRUE))
  })
  
  observeEvent(input$conf_suppression_utilisateur, {
    if (is.null(input$conf_suppression_utilisateur) ||
        input$conf_suppression_utilisateur < 1) return()
    id <- edition_utilisateur$id_a_supprimer
    if (is.null(id)) { removeModal(); return() }
    r <- try({
      liste <- supprimer_utilisateur(charger_utilisateurs(), id)
      enregistrer_utilisateurs(liste, paste("suppression de", id), session_user$u$id)
    }, silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")), type = "error", duration = 8)
      return()
    }
    utilisateurs_version(utilisateurs_version() + 1)
    edition_utilisateur$id_a_supprimer <- NULL
    removeModal()
  })
  
  observeEvent(input$reinitialiser_mdp, {
    edition_utilisateur$id_mdp <- input$reinitialiser_mdp
    showModal(modalDialog(
      title = "Réinitialiser le mot de passe",
      passwordInput("nouveau_mdp", "Nouveau mot de passe"),
      passwordInput("nouveau_mdp2", "Confirmer"),
      footer = tagList(modalButton("Annuler"),
                       actionButton("conf_nouveau_mdp", "Enregistrer",
                                    class = "btn-primary")),
      easyClose = TRUE))
  })
  
  observeEvent(input$conf_nouveau_mdp, {
    if (is.null(input$conf_nouveau_mdp) || input$conf_nouveau_mdp < 1) return()
    id <- edition_utilisateur$id_mdp
    if (is.null(id)) { removeModal(); return() }
    if (!nzchar(input$nouveau_mdp) || !identical(input$nouveau_mdp, input$nouveau_mdp2)) {
      showNotification("Les deux mots de passe doivent être identiques.", type = "error")
      return()
    }
    r <- try({
      liste <- changer_mot_de_passe(charger_utilisateurs(), id, input$nouveau_mdp)
      enregistrer_utilisateurs(liste, paste("mot de passe réinitialisé pour", id),
                               session_user$u$id)
    }, silent = TRUE)
    if (inherits(r, "try-error")) {
      showNotification(conditionMessage(attr(r, "condition")), type = "error", duration = 8)
      return()
    }
    utilisateurs_version(utilisateurs_version() + 1)
    edition_utilisateur$id_mdp <- NULL
    removeModal()
  })
  
  
  ## ================================================================ ##
  ##  K. COMPARER LES SERVICES (ADMIN UNIQUEMENT)                     ##
  ## ================================================================ ##
  #
  #  Un même indicateur, une même année, compare a travers TOUS les
  #  périmètres qui le renseignent - voir detecter_ecarts_perimetres()
  #  dans Analyse_V4.R pour la methode et pourquoi la mediane/IQR sont
  #  preferees a une moyenne/ecart-type classique.
  #
  #  Reserve a l'admin : cet écran regarde les donnees de plusieurs
  #  services a la fois, ce qu'un chef de service ne doit voir que pour
  #  les siens.
  
  ecran_comparaison <- function() {
    # Année proposée par défaut : la dernière renseignée chez au moins un
    # service, pas l'année civile (souvent encore vide). isolate() : cette
    # fonction est appelée depuis output$page, qui ne doit dépendre que de
    # nav$ecran - sans lui, toute modification du référentiel
    # reconstruirait l'écran entier et effacerait les choix en cours.
    annee_defaut <- derniere_annee_renseignee(isolate(nav$ref))
    annee_defaut <- if (is.na(annee_defaut)) as.integer(format(Sys.Date(), "%Y"))
                    else as.integer(annee_defaut)
    tagList(
      div(class = "carte",
          h4("Comparer les services"),
          div(class = "aide",
              "Compare la valeur d'un même indicateur chez tous les services qui le ",
              "renseignent. Les écarts à la moyenne et à la médiane s'affichent dès 2 ",
              "services. En courbe, chaque service garde sa propre couleur, sur toutes ",
              "les années enregistrées."),
          fluidRow(
            column(3, numericInput("comp_annee", "Année de référence",
                                   value = annee_defaut,
                                   min = 2000, max = 2100, step = 1)),
            column(5, uiOutput("comp_choix_indicateur")),
            column(4,
                   radioButtons("comp_type_graphique", "Graphique",
                                choices = c("Barres" = "barres",
                                            "Courbe" = "courbe"),
                                selected = "barres", inline = TRUE),
                   conditionalPanel(
                     condition = "input.comp_type_graphique == 'courbe'",
                     fluidRow(
                       column(6, uiOutput("comp_annee_debut")),
                       column(6, uiOutput("comp_annee_fin"))
                     )))
          ),
          uiOutput("comp_direction_rapide_ui"),
          uiOutput("comp_famille_rapide_ui"),
          uiOutput("comp_choix_services")),
      uiOutput("comp_resultats")
    )
  }
  
  output$comp_choix_indicateur <- renderUI({
    annee <- input$comp_annee
    if (is.null(annee) || !is.finite(annee)) return(NULL)
    d <- indicateurs_disponibles_annee(nav$ref, as.character(as.integer(annee)))
    # Deux causes possibles d'une liste vide, deux messages : l'année n'a
    # aucune donnée chez personne, ou des données existent mais aucun
    # indicateur n'est coché « Évolution ». Les confondre envoyait
    # l'utilisateur cocher des cases déjà cochées.
    if (nrow(d) == 0) {
      return(div(class = "aide",
                 paste0("Aucun service n'a de données enregistrées pour ",
                        as.integer(annee), ". Choisir une autre année de référence.")))
    }
    # Seuls les indicateurs dont la case "Évolution" est cochée : c'est
    # le même réglage que celui qui pilote les courbes pluriannuelles,
    # donc un seul endroit a tenir a jour pour decider ce qui est
    # comparable entre services.
    d <- d[!is.na(d$graphe_evolution) & d$graphe_evolution, , drop = FALSE]
    if (nrow(d) == 0) {
      return(div(class = "aide",
                 "Aucun indicateur n'est coché pour l'évolution sur cette année. ",
                 "Ouvrir une année, onglet Indicateurs et calculs, et cocher ",
                 "la case \"Évolution\" de l'indicateur voulu dans le tableau."))
    }
    lib <- paste0(d$nom, " (", d$nb_perimetres, " service(s))")
    # La comparaison se fait par CODE : deux services qui ont donné le
    # même libellé à deux codes différents produisent deux lignes au même
    # nom. On affiche alors le code, seul moyen de savoir laquelle est
    # laquelle.
    doublon <- tolower(trimws(d$nom)) %in% tolower(trimws(d$nom[duplicated(tolower(trimws(d$nom)))]))
    lib[doublon] <- paste0(lib[doublon], " - code : ", d$id[doublon])
    sel_actuel <- isolate(input$comp_indicateur)
    sel <- if (!is.null(sel_actuel) && any(sel_actuel %in% d$id))
      sel_actuel[sel_actuel %in% d$id] else d$id[1]
    # Des cases a cocher plutot qu'une liste a selection multiple : dans
    # une liste native, cliquer un element DESELECTIONNE tous les
    # autres, et il faut Ctrl+clic pour en retirer un seul - personne ne
    # le devine. Ici un clic = une case, comme pour les services juste
    # en dessous.
    checkboxGroupInput("comp_indicateur", "Indicateurs",
                       choices = stats::setNames(d$id, lib), selected = sel)
  })
  
  # Une couleur distincte par indicateur, repartie sur le cercle des
  # teintes : c'est la même construction que la palette par defaut de
  # ggplot, donc des couleurs lisibles et bien separees quel que soit
  # leur nombre. Volontairement calculee ici plutot que de reprendre la
  # couleur propre a chaque indicateur : deux indicateurs peuvent tres
  # bien avoir recu la même couleur dans leur formulaire, ce qui les
  # rendrait indistinguables sur un graphique qui les superpose.
  palette_indicateurs <- function(n) {
    if (n <= 0) return(character(0))
    grDevices::hcl(h = seq(15, 375, length.out = n + 1)[seq_len(n)], c = 80, l = 50)
  }
  
  # Tous les services qui renseignent AU MOINS UN des indicateurs
  # retenus, AVANT filtrage : c'est la liste qui peuple les cases a
  # cocher. Le calcul des ecarts se fait ensuite sur la seule selection
  # (donnees_comparaison).
  comparaison_services_possibles <- reactive({
    req(input$comp_indicateur, input$comp_annee)
    annee <- as.character(as.integer(input$comp_annee))
    morceaux <- lapply(input$comp_indicateur, function(id)
      comparer_perimetres(nav$ref, id, annee))
    d <- do.call(rbind, morceaux)
    if (is.null(d) || nrow(d) == 0) return(d)
    d[!duplicated(d$slug), c("slug", "libelle"), drop = FALSE]
  })
  
  # Rattache famille_id et famille_nom aux services disponibles pour la
  # comparaison en cours - la seule chose qui manque a
  # comparaison_services_possibles() pour regrouper le panneau par
  # direction puis par famille, comme Vue Direction.
  comp_services_avec_famille <- reactive({
    d <- comparaison_services_possibles()
    if (is.null(d) || nrow(d) == 0) return(d)
    perims <- lister_perimetres(nav$ref)
    merge(d, perims[, c("slug", "famille_id", "famille_nom")],
         by = "slug", all.x = TRUE)
  })

  # Chaque liste et son bouton « Ajouter » sont construits ENSEMBLE : un
  # bouton seul, sans la liste dont il dépend, restait affiché sans rien
  # à ajouter. Les sorties portent le suffixe _ui pour ne pas partager
  # leur identifiant avec la liste qu'elles contiennent (deux éléments
  # avec le même id dans une page, c'est un comportement indéfini).
  ligne_ajout_rapide <- function(liste, id_bouton) {
    fluidRow(
      column(5, liste),
      column(2, div(style = "padding-top:24px;",
                    actionButton(id_bouton, "Ajouter", class = "btn-default btn-sm"))))
  }

  output$comp_direction_rapide_ui <- renderUI({
    d <- comp_services_avec_famille()
    if (length(nav$directions) == 0 || is.null(d) || nrow(d) == 0) return(NULL)
    ligne_ajout_rapide(
      selectInput("comp_direction_rapide", "Ajouter toute une direction d'un coup",
                  choices = stats::setNames(vapply(nav$directions, function(d) d$id, character(1)),
                                            vapply(nav$directions, function(d) d$nom, character(1)))),
      "comp_ajouter_direction")
  })

  output$comp_famille_rapide_ui <- renderUI({
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) return(NULL)
    ligne_ajout_rapide(
      selectInput("comp_famille_rapide", "Ajouter tout un métier d'un coup",
                  choices = unique(d$famille_nom)),
      "comp_ajouter_famille")
  })

  # Un panneau par direction, lui-même divisé en un panneau par
  # famille - le même regroupement que Vue Direction, mais restreint
  # aux seuls services qui renseignent au moins un des indicateurs
  # retenus (comparaison_services_possibles). Par défaut tout est
  # coché dans chaque panneau : la comparaison complète reste le point
  # de départ, le filtre sert à resserrer volontairement.
  # Dernière sélection connue de chaque panneau de famille
  # (<prefixe><id famille>). Elle sert à distinguer deux situations où
  # l'input du panneau vaut NULL :
  #   - le panneau n'a encore jamais été affiché -> tout cocher (défaut) ;
  #   - l'utilisateur a TOUT décoché -> respecter ce choix.
  # Sans cette mémoire, reconstruire les panneaux (en ajoutant un
  # indicateur, par exemple) recochait toute une famille décochée.
  # Utilisée par Comparer les services ET Vue Direction : un seul endroit
  # pour cette règle.
  #   familles : un reactive qui renvoie les id de famille affichées
  memo_selections_familles <- function(prefixe, familles) {
    memo <- reactiveValues()
    observe({
      for (fid in familles()) {
        id_champ <- paste0(prefixe, slugifier(fid))
        val <- input[[id_champ]]
        if (!is.null(val)) {
          memo[[id_champ]] <- val
        } else if (!is.null(isolate(memo[[id_champ]]))) {
          # NULL APRÈS une sélection connue : c'est un décochage complet.
          memo[[id_champ]] <- character(0)
        }
      }
    })
    memo
  }

  comp_memo_selection <- memo_selections_familles("comp_perim_", reactive({
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) character(0) else unique(d$famille_id)
  }))

  output$comp_choix_services <- renderUI({
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) return(NULL)
    groupes <- groupes_direction_famille(nav$directions, d)
    tagList(lapply(names(groupes), function(nom_dir) {
      div(class = "panneau-metier", style = "border-color:#B8C4CD;",
          h4(nom_dir),
          tagList(lapply(groupes[[nom_dir]], function(fid) {
            sous <- d[d$famille_id == fid, , drop = FALSE]
            if (nrow(sous) == 0) return(NULL)
            id_champ <- paste0("comp_perim_", slugifier(fid))
            sel <- isolate(comp_memo_selection[[id_champ]])
            if (is.null(sel)) sel <- sous$slug else sel <- sel[sel %in% sous$slug]
            div(class = "panneau-metier",
                h5(sous$famille_nom[1]),
                checkboxGroupInput(id_champ, NULL,
                                  choices = stats::setNames(sous$slug, sous$libelle),
                                  selected = sel, inline = TRUE))
          })))
    }))
  })

  # Recombine les sélections de tous les panneaux de famille en une
  # seule liste de slugs - c'est elle que lit tout le reste de l'écran,
  # jamais un champ de panneau individuel.
  comp_services_selectionnes <- reactive({
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) return(character(0))
    unlist(lapply(unique(d$famille_id), function(fid) {
      input[[paste0("comp_perim_", slugifier(fid))]]
    }))
  })

  observeEvent(input$comp_ajouter_direction, {
    req(input$comp_direction_rapide)
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) return()
    slugs_dir <- perimetres_direction(nav$directions, nav$ref, input$comp_direction_rapide)
    d2 <- d[d$slug %in% slugs_dir, , drop = FALSE]
    if (nrow(d2) == 0) return()
    for (fid in unique(d2$famille_id)) {
      id_champ <- paste0("comp_perim_", slugifier(fid))
      actuel <- input[[id_champ]]
      if (is.null(actuel)) actuel <- character(0)
      nouveaux <- d2$slug[d2$famille_id == fid]
      updateCheckboxGroupInput(session, id_champ, selected = union(actuel, nouveaux))
    }
  })

  observeEvent(input$comp_ajouter_famille, {
    req(input$comp_famille_rapide)
    d <- comp_services_avec_famille()
    if (is.null(d) || nrow(d) == 0) return()
    sous <- d[d$famille_nom == input$comp_famille_rapide, , drop = FALSE]
    if (nrow(sous) == 0) return()
    fid <- sous$famille_id[1]
    id_champ <- paste0("comp_perim_", slugifier(fid))
    actuel <- input[[id_champ]]
    if (is.null(actuel)) actuel <- character(0)
    updateCheckboxGroupInput(session, id_champ, selected = union(actuel, sous$slug))
  })
  
  # Un tableau empile : les mêmes colonnes qu'avant, plus "indicateur"
  # (le libellé) et "couleur". Chaque indicateur garde ses propres
  # mediane, moyenne et seuils - ils sont calcules serie par serie,
  # jamais en melangeant des indicateurs qui n'ont ni la même unite ni
  # le même ordre de grandeur.
  donnees_comparaison <- reactive({
    req(input$comp_indicateur, input$comp_annee)
    annee <- as.character(as.integer(input$comp_annee))
    ids <- input$comp_indicateur
    noms <- indicateurs_disponibles_annee(nav$ref, annee)
    couleurs <- palette_indicateurs(length(ids))
    
    morceaux <- lapply(seq_along(ids), function(k) {
      d <- detecter_ecarts_perimetres(nav$ref, ids[k], annee,
                                      slugs = comp_services_selectionnes())
      if (nrow(d) == 0) return(NULL)
      nom <- noms$nom[noms$id == ids[k]]
      d$indicateur <- if (length(nom) > 0) nom[1] else ids[k]
      d$couleur <- couleurs[k]
      d
    })
    morceaux <- Filter(Negate(is.null), morceaux)
    if (length(morceaux) == 0) return(NULL)
    do.call(rbind, morceaux)
  })
  
  # L'union des années enregistrees chez les services actuellement
  # coches (ou, avant toute selection, chez tous les services possibles
  # pour les indicateurs retenus) : sert de bornes par defaut a la
  # courbe pluriannuelle.
  comp_annees_disponibles <- reactive({
    slugs <- comp_services_selectionnes()
    if (is.null(slugs) || length(slugs) == 0) {
      d <- comparaison_services_possibles()
      slugs <- if (is.null(d)) character(0) else d$slug
    }
    if (length(slugs) == 0) return(character(0))
    sort(unique(unlist(lapply(slugs, annees_renseignees))))
  })
  
  output$comp_annee_debut <- renderUI({
    annees <- comp_annees_disponibles()
    if (length(annees) == 0) return(NULL)
    sel <- isolate(input$comp_annee_debut)
    sel <- if (!is.null(sel) && sel %in% annees) sel else annees[1]
    selectInput("comp_annee_debut", "De", choices = annees, selected = sel)
  })
  
  output$comp_annee_fin <- renderUI({
    annees <- comp_annees_disponibles()
    if (length(annees) == 0) return(NULL)
    sel <- isolate(input$comp_annee_fin)
    sel <- if (!is.null(sel) && sel %in% annees) sel else annees[length(annees)]
    selectInput("comp_annee_fin", "A", choices = annees, selected = sel)
  })
  
  # Une couleur distincte par SERVICE (pas par indicateur : en courbe,
  # l'indicateur devient le panneau, c'est le service qui distingue les
  # lignes a l'interieur d'un panneau). Même construction que
  # palette_indicateurs, reutilisee sous un autre nom pour rester
  # lisible sur ce qu'elle colore ici.
  palette_services <- palette_indicateurs
  
  # Même principe empile que donnees_comparaison, mais pluriannuel et
  # par service plutot que par indicateur : une ligne par
  # (indicateur, service, année). series_comparees() garde chaque
  # service séparé - rien n'est somme ni moyenne, à la différence de
  # Vue Direction.
  donnees_comparaison_courbe <- reactive({
    req(input$comp_indicateur)
    slugs_choisis <- comp_services_selectionnes()
    req(slugs_choisis)
    db <- input$comp_annee_debut
    df <- input$comp_annee_fin
    noms <- indicateurs_disponibles_annee(nav$ref, as.character(as.integer(input$comp_annee)))
    services <- comparaison_services_possibles()
    
    morceaux <- lapply(input$comp_indicateur, function(id) {
      s <- series_comparees(slugs_choisis, id,
                            annee_debut = if (!is.null(db) && nzchar(db)) db else NULL,
                            annee_fin   = if (!is.null(df) && nzchar(df)) df else NULL)
      if (nrow(s) == 0) return(NULL)
      nom <- noms$nom[noms$id == id]
      s$indicateur <- if (length(nom) > 0) nom[1] else id
      s$libelle <- services$libelle[match(s$slug, services$slug)]
      s
    })
    morceaux <- Filter(Negate(is.null), morceaux)
    if (length(morceaux) == 0) return(NULL)
    do.call(rbind, morceaux)
  })
  
  output$comp_resultats <- renderUI({
    req(input$comp_indicateur)
    courbe <- identical(input$comp_type_graphique, "courbe")
    # Le graphique en courbe et le tableau/barres ne partagent pas la
    # même source : l'un est pluriannuel par service, l'autre porte sur
    # une seule année avec moyenne/mediane. Chacun doit être juge sur sa
    # propre donnee, sinon un message d'erreur pourrait s'afficher a
    # tort (ex: aucune donnee pour l'année de référence alors que la
    # courbe, sur une autre plage d'années, en a bien).
    d_graph <- if (courbe) donnees_comparaison_courbe() else donnees_comparaison()
    if (is.null(d_graph) || nrow(d_graph) == 0) {
      return(div(class = "carte aide",
                 if (courbe)
                   "Aucun service sélectionné ne renseigne le ou les indicateurs choisis sur cette plage d'années."
                 else
                   "Aucun service ne renseigne le ou les indicateurs choisis pour cette année."))
    }
    
    n_serv <- length(unique(d_graph$slug))
    # L'avertissement "un seul service" et le tableau de detail restent
    # bases sur l'année de référence : c'est elle qui porte la
    # comparaison moyenne/mediane, quel que soit le graphique affiche a
    # côté.
    d_tbl <- donnees_comparaison()
    n_serv_tbl <- if (is.null(d_tbl)) 0 else length(unique(d_tbl$slug))
    msg <- if (!courbe && n_serv_tbl < 2) {
      paste0("Un seul service comparé : la moyenne et la médiane valent sa propre ",
             "valeur, les écarts sont donc nuls par construction. Ajouter au moins un ",
             "autre service pour que la comparaison ait un sens.")
    } else ""
    
    # Avec un panneau par indicateur empile verticalement, une hauteur
    # fixe ecraserait les panneaux des que plusieurs indicateurs sont
    # coches : elle suit donc le nombre de panneaux ET le nombre de
    # services, qui font chacun une ligne (barres) ou un point (courbe)
    # dans un panneau.
    n_ind <- length(unique(d_graph$indicateur))
    hauteur <- max(320, n_ind * (80 + 28 * n_serv))
    
    tagList(
      if (nzchar(msg)) div(class = "alerte", msg),
      div(class = "carte", plotly::plotlyOutput("graph_comparaison",
                                                height = paste0(hauteur, "px"))),
      if (!is.null(d_tbl) && nrow(d_tbl) > 0)
        div(class = "carte", h4("Détail par service (année de référence)"),
            DT::DTOutput("tbl_comparaison"))
    )
  })
  
  output$graph_comparaison <- plotly::renderPlotly({
    courbe <- identical(input$comp_type_graphique, "courbe")
    
    if (courbe) {
      # Mode pluriannuel : x = année, une ligne par SERVICE (couleur
      # fixee par palette_services()), un panneau par indicateur. Rien
      # a voir avec le mode barres ci-dessous, qui compare une seule
      # année - les deux modes ont des sources et des axes differents.
      d <- donnees_comparaison_courbe()
      if (is.null(d) || nrow(d) == 0) return(plotly::plotly_empty())
      # Une année manquante chez un service interrompt sa courbe au lieu
      # d'être enjambée par une droite (completer_annees, Analyse_V4.R).
      d <- completer_annees(d, c("indicateur", "slug", "libelle"))

      d$texte <- paste0(d$libelle, "<br>", d$indicateur, "<br>", d$annee,
                        " : ", sapply(d$valeur, fmt))
      
      services <- unique(d$libelle)
      d$libelle <- factor(d$libelle, levels = services)
      couleurs_serv <- stats::setNames(palette_services(length(services)), services)

      # Même estimation automatique que sur l'onglet Evolution : une
      # droite de tendance par service ET par indicateur, prolongee
      # d'un an depuis la dernière année affichee, en pointille. Un
      # service qui n'a qu'une seule année sur cet indicateur n'a pas
      # de tendance possible et n'est pas prolonge.
      proj <- do.call(rbind, lapply(unique(d$indicateur), function(ind) {
        do.call(rbind, lapply(services, function(serv) {
          s <- d[d$indicateur == ind & d$libelle == serv & is.finite(d$valeur),
                 c("annee", "valeur"), drop = FALSE]
          p1 <- projeter_tendance(s, 1)
          if (!isTRUE(p1$ok)) return(NULL)
          derniere <- s[which.max(as.integer(s$annee)), ]
          pr <- p1$projections[1, ]
          fourchette <- if (is.finite(pr$borne_basse))
            paste0("<br>fourchette probable : ", fmt(pr$borne_basse), " \u00e0 ", fmt(pr$borne_haute))
          else ""
          data.frame(
            indicateur = ind, libelle = serv,
            annee = c(derniere$annee, pr$annee),
            valeur = c(derniere$valeur, pr$valeur),
            texte = c(paste0(serv, "<br>", ind, "<br>", derniere$annee, " : ", fmt(derniere$valeur)),
                      paste0(serv, "<br>", ind, "<br>", pr$annee, " (estimation) : ", fmt(pr$valeur),
                             fourchette, "<br>fiabilit\u00e9 : ", p1$fiabilite)),
            estime = c(FALSE, TRUE),
            stringsAsFactors = FALSE)
        }))
      }))
      # Un panneau par indicateur, chacun avec son propre axe des
      # valeurs : sans ça, un montant en millions et une efficience
      # proche de 1 partageraient une échelle qui rendrait la seconde
      # invisible. La légende (les services) n'apparaît qu'une fois :
      # mêmes couleurs dans tous les panneaux.
      indics <- unique(as.character(d$indicateur))
      panneaux <- lapply(seq_along(indics), function(k) {
        di <- d[d$indicateur == indics[k], , drop = FALSE]
        pi <- if (is.null(proj)) NULL else proj[proj$indicateur == indics[k], , drop = FALSE]
        g <- plotly_courbes(di, "libelle", couleurs_serv, pi, legende = (k == 1))
        if (length(indics) > 1) titre_panneau(g, indics[k]) else g
      })
      if (length(panneaux) == 1) return(panneaux[[1]])
      plotly::subplot(panneaux, nrows = length(panneaux), shareX = TRUE,
                      margin = 0.06)

    } else {
      d <- donnees_comparaison()
      if (is.null(d) || nrow(d) == 0) return(plotly::plotly_empty())
      
      d$texte <- paste0(d$libelle, "<br>", d$indicateur,
                        "<br>valeur : ", sapply(d$valeur, fmt))
      
      # Une couleur par indicateur, fixée par palette_indicateurs() et
      # transportée dans la colonne "couleur", reprise telle quelle par
      # chaque panneau.
      niveaux <- unique(d$indicateur)
      d$indicateur <- factor(d$indicateur, levels = niveaux)
      couleurs <- d$couleur[match(niveaux, as.character(d$indicateur))]
      
      # Les services sont ranges par la valeur du PREMIER indicateur
      # choisi : avec plusieurs series, un classement par valeur n'a
      # plus de sens unique - il en faudrait un par indicateur. Le
      # premier sert donc de référence stable, et l'ordre ne saute pas
      # d'une selection a l'autre.
      ref <- d[as.character(d$indicateur) == niveaux[1], c("libelle", "valeur")]
      ordre <- ref$libelle[order(ref$valeur)]
      autres <- setdiff(unique(d$libelle), ordre)
      d$libelle <- factor(d$libelle, levels = c(ordre, autres))
      
      plusieurs <- length(niveaux) > 1
      
      # Barres horizontales (service en ordonnée, valeur en abscisse),
      # UN PANNEAU PAR INDICATEUR, chacun avec son propre axe des
      # valeurs - même raison que pour la courbe ci-dessus.
      panneaux <- lapply(seq_along(niveaux), function(k) {
        dk <- d[as.character(d$indicateur) == niveaux[k], , drop = FALSE]
        g <- plotly::plot_ly(dk, x = ~valeur, y = ~libelle, type = "bar",
                             orientation = "h", name = niveaux[k],
                             marker = list(color = couleurs[k]),
                             text = ~texte, hoverinfo = "text", textposition = "none",
                             showlegend = FALSE) |>
          plotly::layout(xaxis = list(title = "", gridcolor = "#ECEFF1"),
                         yaxis = list(title = ""),
                         margin = list(l = 10, r = 10, t = 20, b = 20))
        # La ligne de médiane n'a de sens qu'avec UN seul indicateur :
        # plusieurs indicateurs ont chacun la leur, et une seule ligne
        # au milieu de séries d'ordres de grandeur différents serait
        # trompeuse. Le détail chiffré reste dans le tableau en dessous.
        if (!plusieurs && "mediane_pairs" %in% names(dk) && is.finite(dk$mediane_pairs[1])) {
          g <- plotly::layout(g, shapes = list(list(
            type = "line", x0 = dk$mediane_pairs[1], x1 = dk$mediane_pairs[1],
            y0 = 0, y1 = 1, yref = "paper",
            line = list(color = "#4A5F70", dash = "dash", width = 1.5))))
        }
        if (plusieurs) titre_panneau(g, niveaux[k]) else g
      })
      if (length(panneaux) == 1) return(panneaux[[1]])
      plotly::subplot(panneaux, nrows = length(panneaux), shareX = FALSE,
                      shareY = FALSE, margin = 0.06)
    }
  })
  
  outputOptions(output, "graph_comparaison", suspendWhenHidden = FALSE)
  
  output$tbl_comparaison <- DT::renderDT({
    d <- donnees_comparaison()
    paires <- c("Écart à la moyenne" = ".moy_num", "Écart à la médiane" = ".med_num")
    vide <- data.frame(Indicateur = character(0), Service = character(0),
                       Valeur = character(0),
                       "Ecart a la moyenne" = character(0),
                       "Ecart a la mediane" = character(0),
                       .moy_num = numeric(0), .med_num = numeric(0),
                       stringsAsFactors = FALSE, check.names = FALSE)
    names(vide)[4:5] <- names(paires)
    if (is.null(d) || nrow(d) == 0) return(table_coloree(vide, paires))
    
    pct <- function(x) vapply(x, function(v)
      if (is.finite(v)) paste0(if (v > 0) "+" else "", fmt(v), " %") else "--",
      character(1))
    num <- function(x) ifelse(is.finite(x), x, 0)
    
    df <- data.frame(
      Indicateur = as.character(d$indicateur),
      Service = d$libelle,
      Valeur = vapply(d$valeur, fmt, character(1)),
      "Ecart a la moyenne" = pct(d$ecart_moyenne_pct),
      "Ecart a la mediane" = pct(d$ecart_mediane_pct),
      .moy_num = num(d$ecart_moyenne_pct),
      .med_num = num(d$ecart_mediane_pct),
      stringsAsFactors = FALSE, check.names = FALSE
    )
    names(df)[4:5] <- names(paires)
    table_coloree(df, paires)
  })
  
  
  ## ================================================================ ##
  ##  L. VUE DIRECTION (REGROUPEMENT LIBRE DE PERIMETRES)             ##
  ## ================================================================ ##
  #
  #  Accessible a qui a l'onglet "direction" - admin toujours, un chef
  #  de service seulement si on le lui accorde explicitement depuis
  #  l'écran Utilisateurs. Volontairement limite a une vue d'evolution
  #  consolidee : pas de simulation possible ici, un regroupement de
  #  plusieurs services n'a pas de formule ni de curseurs qui lui
  #  appartiennent en propre.
  
  ecran_direction <- function() {
    tagList(
      div(class = "carte",
          h4("Vue Direction"),
          div(class = "aide",
              "Regroupe un même indicateur, par libellé, à travers tous les services ",
              "et métiers sélectionnés - une somme ou une moyenne, au choix. ",
              "Le regroupement se fait par NOM, pas par code technique : deux services ",
              "n'ont aucune raison d'avoir choisi le même code pour la même mesure. ",
              "\"Comparer les directions\" trace un agrégat par direction, chacune avec ",
              "sa propre couleur, sans avoir besoin de composer une sélection à la main.")),
      div(class = "carte",
          h4("Périmètres inclus"),
          fluidRow(
            column(5, uiOutput("direction_direction_rapide_ui")),
            column(2, div(style = "padding-top:24px;",
                          actionButton("direction_ajouter_direction", "Ajouter",
                                       class = "btn-default btn-sm"))),
            column(2, div(style = "padding-top:24px;",
                          actionButton("direction_vider", "Tout retirer",
                                       class = "btn-default btn-sm")))
          ),
          fluidRow(
            column(5, uiOutput("direction_choix_famille_rapide")),
            column(2, div(style = "padding-top:24px;",
                          actionButton("direction_ajouter_famille", "Ajouter",
                                       class = "btn-default btn-sm")))
          ),
          uiOutput("direction_choix_perimetres")),
      uiOutput("direction_reglages")
    )
  }

  output$direction_direction_rapide_ui <- renderUI({
    if (length(nav$directions) == 0) return(NULL)
    selectInput("direction_direction_rapide", "Ajouter toute une direction d'un coup",
               choices = stats::setNames(vapply(nav$directions, function(d) d$id, character(1)),
                                        vapply(nav$directions, function(d) d$nom, character(1))))
  })

  output$direction_choix_famille_rapide <- renderUI({
    perims <- lister_perimetres(nav$ref)
    if (nrow(perims) == 0) return(NULL)
    selectInput("direction_famille_rapide", "Ajouter tout un métier d'un coup",
                choices = unique(perims$famille_nom))
  })

  # Un panneau par DIRECTION, lui-même divisé en un panneau par
  # FAMILLE : plus lisible qu'une seule longue liste plate dès que
  # plusieurs métiers, et à plus forte raison plusieurs directions,
  # existent. Chaque panneau de famille garde son propre identifiant de
  # champ (direction_perim_<id famille>), donc son propre état côté
  # client - direction_perimetres_selectionnes() les recombine ensuite
  # en une seule liste, la seule chose dont le reste de l'écran a
  # besoin.
  # Par défaut, tous les périmètres sont cochés, comme dans Comparer les
  # services : le regroupement complet est le point de départ, et l'on
  # retire ce qu'on ne veut pas (ou « Tout retirer » pour repartir de
  # zéro). La mémoire garde un panneau entièrement décoché tel quel.
  direction_memo_selection <- memo_selections_familles("direction_perim_", reactive({
    unique(lister_perimetres(nav$ref)$famille_id)
  }))

  output$direction_choix_perimetres <- renderUI({
    perims <- lister_perimetres(nav$ref)
    if (nrow(perims) == 0) {
      return(div(class = "vide-nav", "Aucun périmètre dans l'arborescence."))
    }
    groupes <- groupes_direction_famille(nav$directions, perims)
    tagList(lapply(names(groupes), function(nom_dir) {
      div(class = "panneau-metier", style = "border-color:#B8C4CD;",
          h4(nom_dir),
          tagList(lapply(groupes[[nom_dir]], function(fid) {
            sous <- perims[perims$famille_id == fid, , drop = FALSE]
            if (nrow(sous) == 0) return(NULL)
            id_champ <- paste0("direction_perim_", slugifier(fid))
            sel <- isolate(direction_memo_selection[[id_champ]])
            if (is.null(sel)) sel <- sous$slug else sel <- sel[sel %in% sous$slug]
            div(class = "panneau-metier",
                h5(sous$famille_nom[1]),
                checkboxGroupInput(id_champ, NULL,
                                  choices = stats::setNames(sous$slug, sous$libelle),
                                  selected = sel, inline = TRUE))
          })))
    }))
  })

  # Recombine les selections de tous les panneaux de famille en une
  # seule liste de slugs - c'est elle que lit tout le reste de l'écran,
  # jamais un champ de panneau individuel.
  direction_perimetres_selectionnes <- reactive({
    perims <- lister_perimetres(nav$ref)
    if (nrow(perims) == 0) return(character(0))
    unlist(lapply(unique(perims$famille_id), function(fid) {
      input[[paste0("direction_perim_", slugifier(fid))]]
    }))
  })

  observeEvent(input$direction_ajouter_direction, {
    req(input$direction_direction_rapide)
    slugs_dir <- perimetres_direction(nav$directions, nav$ref, input$direction_direction_rapide)
    if (length(slugs_dir) == 0) return()
    perims <- lister_perimetres(nav$ref)
    perims_dir <- perims[perims$slug %in% slugs_dir, , drop = FALSE]
    for (fid in unique(perims_dir$famille_id)) {
      id_champ <- paste0("direction_perim_", slugifier(fid))
      actuel <- input[[id_champ]]
      if (is.null(actuel)) actuel <- character(0)
      nouveaux <- perims_dir$slug[perims_dir$famille_id == fid]
      updateCheckboxGroupInput(session, id_champ, selected = union(actuel, nouveaux))
    }
  })

  observeEvent(input$direction_ajouter_famille, {
    req(input$direction_famille_rapide)
    perims <- lister_perimetres(nav$ref)
    fam <- input$direction_famille_rapide
    sous <- perims[perims$famille_nom == fam, , drop = FALSE]
    if (nrow(sous) == 0) return()
    fid <- sous$famille_id[1]
    id_champ <- paste0("direction_perim_", slugifier(fid))
    actuel <- input[[id_champ]]
    if (is.null(actuel)) actuel <- character(0)
    updateCheckboxGroupInput(session, id_champ, selected = union(actuel, sous$slug))
  })

  observeEvent(input$direction_vider, {
    perims <- lister_perimetres(nav$ref)
    for (fid in unique(perims$famille_id)) {
      updateCheckboxGroupInput(session, paste0("direction_perim_", slugifier(fid)),
                               selected = character(0))
    }
  })
  
  # Cette carte se reconstruit quand la SELECTION de périmètres change -
  # une action volontaire et peu frequente. Les widgets internes preservent leur valeur
  # actuelle via isolate(), pour ne pas se reinitialiser a chaque ajout
  # ou retrait d'un périmètre.
  # Les groupes du mode "Comparer les directions" : un par direction
  # ayant au moins un périmètre, plus "Sans direction" si des familles
  # n'appartiennent encore à aucune direction - jamais un périmètre
  # perdu, comme partout ailleurs dans ce module.
  direction_groupes_comparaison <- reactive({
    perims <- lister_perimetres(nav$ref)
    groupes <- list()
    for (d in nav$directions) {
      slugs_d <- perimetres_direction(nav$directions, nav$ref, d$id)
      if (length(slugs_d) > 0) groupes[[d$nom]] <- slugs_d
    }
    assignees <- unique(unlist(lapply(nav$directions, function(d) d$familles)))
    sans_dir_fam <- setdiff(unique(perims$famille_id), assignees)
    if (length(sans_dir_fam) > 0) {
      slugs_sd <- perims$slug[perims$famille_id %in% sans_dir_fam]
      if (length(slugs_sd) > 0) groupes[["Sans direction"]] <- slugs_sd
    }
    groupes
  })

  output$direction_reglages <- renderUI({
    # Volontairement PAS isolate() ici : basculer le mode doit
    # reconstruire aussitot les indicateurs et annees disponibles, qui
    # dependent d'un jeu de périmètres totalement différent selon le
    # mode choisi.
    mode <- input$direction_mode
    if (is.null(mode)) mode <- "unique"
    mode_ui <- radioButtons("direction_mode", "Vue",
                            choices = c("Un seul regroupement" = "unique",
                                       "Comparer les directions" = "comparer_direction"),
                            selected = mode, inline = TRUE)

    if (identical(mode, "comparer_direction")) {
      groupes <- direction_groupes_comparaison()
      slugs <- unique(unlist(groupes))
      if (length(groupes) == 0) {
        return(tagList(div(class = "carte", mode_ui),
                       div(class = "carte aide", "Aucun périmètre dans l'arborescence.")))
      }
    } else {
      slugs <- direction_perimetres_selectionnes()
      if (is.null(slugs) || length(slugs) == 0) {
        return(tagList(div(class = "carte", mode_ui),
                       div(class = "carte aide",
                           "Sélectionner au moins un périmètre ci-dessus.")))
      }
    }

    noms <- noms_disponibles_perimetres(slugs)
    if (nrow(noms) == 0) {
      return(tagList(div(class = "carte", mode_ui),
                     div(class = "carte aide",
                         "Aucun indicateur enregistré chez les périmètres concernés.")))
    }
    # Même règle que Comparer les services : seuls les indicateurs dont
    # la case « Évolution » est cochée (chez au moins un service) sont
    # proposés - c'est ce réglage qui dit ce qui se suit dans le temps.
    noms <- noms[noms$graphe_evolution, , drop = FALSE]
    if (nrow(noms) == 0) {
      return(tagList(div(class = "carte", mode_ui),
                     div(class = "carte aide",
                         "Aucun indicateur coché « Évolution » chez les périmètres ",
                         "concernés. Ouvrir une année, onglet Indicateurs et calculs, ",
                         "et cocher la case « Évolution » de l'indicateur voulu.")))
    }
    lib <- paste0(noms$nom, " (", noms$nb_perimetres, "/", length(slugs), " périmètres)")
    choix_noms <- stats::setNames(noms$nom, lib)
    
    sel_ind_actuel <- isolate(input$direction_indicateur)
    sel_ind <- if (!is.null(sel_ind_actuel) && sel_ind_actuel %in% noms$nom) sel_ind_actuel
    else noms$nom[1]
    
    sel_methode <- isolate(input$direction_methode)
    if (is.null(sel_methode)) sel_methode <- "somme"
    
    annees_dispo <- sort(unique(unlist(lapply(slugs, annees_renseignees))))
    sel_debut_actuel <- isolate(input$direction_debut)
    sel_fin_actuel   <- isolate(input$direction_fin)
    sel_debut <- if (!is.null(sel_debut_actuel) && sel_debut_actuel %in% annees_dispo)
      sel_debut_actuel
    else if (length(annees_dispo) > 0) annees_dispo[1] else NULL
    sel_fin <- if (!is.null(sel_fin_actuel) && sel_fin_actuel %in% annees_dispo)
      sel_fin_actuel
    else if (length(annees_dispo) > 0) annees_dispo[length(annees_dispo)] else NULL
    
    tagList(
      div(class = "carte",
          fluidRow(column(12, mode_ui)),
          fluidRow(
            column(4, selectInput("direction_indicateur", "Indicateur (par libellé)",
                                  choices = choix_noms, selected = sel_ind)),
            column(3, radioButtons("direction_methode", "Regroupement",
                                   choices = c("Somme" = "somme", "Moyenne" = "moyenne"),
                                   selected = sel_methode, inline = TRUE)),
            column(2, selectInput("direction_debut", "De",
                                  choices = annees_dispo, selected = sel_debut)),
            column(3, selectInput("direction_fin", "A",
                                  choices = annees_dispo, selected = sel_fin))
          )),
      uiOutput("direction_resultats")
    )
  })
  
  donnees_direction <- reactive({
    slugs <- direction_perimetres_selectionnes()
    nom   <- input$direction_indicateur
    req(slugs, nom, length(slugs) > 0)
    db <- input$direction_debut
    df <- input$direction_fin
    methode <- if (!is.null(input$direction_methode)) input$direction_methode else "somme"
    agreger_perimetres(slugs, nom,
                       annee_debut = if (!is.null(db) && nzchar(db)) db else NULL,
                       annee_fin   = if (!is.null(df) && nzchar(df)) df else NULL,
                       methode = methode)
  })

  # Meme principe que donnees_direction(), mais UN agregat SEPARE par
  # groupe (direction, ou "Sans direction") plutot qu'un seul global -
  # la matière première du mode "Comparer les directions".
  donnees_direction_comparee <- reactive({
    nom <- input$direction_indicateur
    req(nom)
    db <- input$direction_debut
    df <- input$direction_fin
    methode <- if (!is.null(input$direction_methode)) input$direction_methode else "somme"
    groupes <- direction_groupes_comparaison()

    morceaux <- lapply(names(groupes), function(g) {
      r <- agreger_perimetres(groupes[[g]], nom,
                             annee_debut = if (!is.null(db) && nzchar(db)) db else NULL,
                             annee_fin   = if (!is.null(df) && nzchar(df)) df else NULL,
                             methode = methode)
      if (is.null(r) || nrow(r) == 0) return(NULL)
      r$groupe <- g
      r
    })
    morceaux <- Filter(Negate(is.null), morceaux)
    if (length(morceaux) == 0) return(NULL)
    do.call(rbind, morceaux)
  })
  
  output$direction_resultats <- renderUI({
    req(input$direction_indicateur)
    tagList(
      div(class = "carte", plotly::plotlyOutput("graph_direction", height = "380px")),
      div(class = "carte", h4("Détail par année"), DT::DTOutput("tbl_direction"))
    )
  })
  
  output$graph_direction <- plotly::renderPlotly({
    if (identical(input$direction_mode, "comparer_direction")) {
      d <- donnees_direction_comparee()
      if (is.null(d) || nrow(d) == 0 || all(is.na(d$valeur))) return(plotly::plotly_empty())
      d <- completer_annees(d, "groupe")

      # Une couleur distincte par groupe (direction, ou "Sans
      # direction") - la meme construction de palette que Comparer les
      # services, pour rester coherent partout ou plusieurs courbes se
      # superposent.
      groupes_noms <- unique(d$groupe)
      couleurs <- stats::setNames(palette_services(length(groupes_noms)), groupes_noms)
      d$groupe <- factor(d$groupe, levels = groupes_noms)
      d$texte <- paste0(d$groupe, "<br>", d$annee, " : ", sapply(d$valeur, fmt),
                        " (", d$nb_perimetres, " service(s))")

      # Meme estimation automatique qu'ailleurs, mais UNE droite de
      # tendance par groupe plutot qu'une seule globale.
      proj <- do.call(rbind, lapply(groupes_noms, function(g) {
        s <- d[d$groupe == g & is.finite(d$valeur), c("annee", "valeur"), drop = FALSE]
        p1 <- projeter_tendance(s, 1)
        if (!isTRUE(p1$ok)) return(NULL)
        derniere <- s[which.max(as.integer(s$annee)), ]
        pr <- p1$projections[1, ]
        fourchette <- if (is.finite(pr$borne_basse))
          paste0("<br>fourchette probable : ", fmt(pr$borne_basse), " \u00e0 ", fmt(pr$borne_haute))
          else ""
        data.frame(
          groupe = g,
          annee = c(derniere$annee, pr$annee),
          valeur = c(derniere$valeur, pr$valeur),
          texte = c(paste0(g, "<br>", derniere$annee, " : ", fmt(derniere$valeur)),
                    paste0(g, "<br>", pr$annee, " (estimation) : ", fmt(pr$valeur),
                           fourchette, "<br>fiabilit\u00e9 : ", p1$fiabilite)),
          estime = c(FALSE, TRUE),
          stringsAsFactors = FALSE)
      }))
      return(plotly_courbes(d, "groupe", couleurs, proj))
    }

    # --- Mode "Un seul regroupement" : comportement d'origine ------- #
    d <- donnees_direction()
    if (is.null(d) || nrow(d) == 0 || all(is.na(d$valeur))) return(plotly::plotly_empty())
    
    d$texte <- paste0(d$annee, " : ", sapply(d$valeur, fmt),
                      " (", d$nb_perimetres, " service(s))")
    d$serie <- "Regroupement"
    
    # Même estimation automatique que sur Evolution et Comparer les
    # services : la droite de tendance de l'agregat lui-même, prolongee
    # d'un an depuis la dernière année affichee, en pointille. Il n'y a
    # ici qu'UNE seule serie (l'agregat), pas une par indicateur ou par
    # service : pas de boucle nécessaire.
    proj <- NULL
    s <- d[is.finite(d$valeur), c("annee", "valeur"), drop = FALSE]
    p1 <- projeter_tendance(s, 1)
    if (isTRUE(p1$ok)) {
      derniere <- s[which.max(as.integer(s$annee)), ]
      pr <- p1$projections[1, ]
      fourchette <- if (is.finite(pr$borne_basse))
        paste0("<br>fourchette probable : ", fmt(pr$borne_basse), " à ", fmt(pr$borne_haute))
      else ""
      proj <- data.frame(
        serie = "Regroupement",
        annee = c(derniere$annee, pr$annee),
        valeur = c(derniere$valeur, pr$valeur),
        texte = c(paste0(derniere$annee, " : ", fmt(derniere$valeur)),
                  paste0(pr$annee, " (estimation) : ", fmt(pr$valeur),
                         fourchette, "<br>fiabilité : ", p1$fiabilite)),
        estime = c(FALSE, TRUE),
        stringsAsFactors = FALSE)
    }
    
    # Une seule série : pas de légende.
    plotly_courbes(d, "serie", c("Regroupement" = "#17548C"), proj, legende = FALSE)
  })
  
  outputOptions(output, "graph_direction", suspendWhenHidden = FALSE)
  
  output$tbl_direction <- DT::renderDT({
    if (identical(input$direction_mode, "comparer_direction")) {
      entetes_cmp <- c("Direction", "Année", "Valeur", "Services ayant renseigné")
      vide_cmp <- data.frame(Direction = character(0), Annee = character(0),
                             Valeur = character(0),
                             "Services ayant renseigne" = character(0),
                             stringsAsFactors = FALSE, check.names = FALSE)
      names(vide_cmp) <- entetes_cmp
      d <- donnees_direction_comparee()
      if (is.null(d) || nrow(d) == 0) return(vide_cmp)
      groupes <- direction_groupes_comparaison()
      totaux <- vapply(d$groupe, function(g) length(groupes[[g]]), integer(1))
      df_cmp <- data.frame(
        Direction = d$groupe,
        Annee = d$annee,
        Valeur = vapply(d$valeur, function(x) if (is.finite(x)) fmt(x) else "--",
                        character(1)),
        "Services ayant renseigne" = paste0(d$nb_perimetres, " / ", totaux),
        stringsAsFactors = FALSE, check.names = FALSE
      )
      names(df_cmp) <- entetes_cmp
      return(df_cmp)
    }

    d <- donnees_direction()
    entetes_direction <- c("Année", "Valeur", "Services ayant renseigné")
    vide <- data.frame(Annee = character(0), Valeur = character(0),
                       "Services ayant renseigne" = character(0),
                       stringsAsFactors = FALSE, check.names = FALSE)
    names(vide) <- entetes_direction
    if (is.null(d) || nrow(d) == 0) return(vide)
    total_perimetres <- length(direction_perimetres_selectionnes())
    df <- data.frame(
      Annee = d$annee,
      Valeur = vapply(d$valeur, function(x) if (is.finite(x)) fmt(x) else "--",
                      character(1)),
      "Services ayant renseigne" = paste0(d$nb_perimetres, " / ", total_perimetres),
      stringsAsFactors = FALSE, check.names = FALSE
    )
    names(df) <- entetes_direction
    df
  }, rownames = FALSE, selection = "none", options = list(dom = "t", paging = FALSE))
}


shinyApp(ui, server)
