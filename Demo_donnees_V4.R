# =====================================================================
#  Demo_donnees_V4.R  --  jeu de données de démonstration
# ---------------------------------------------------------------------
#  Crée un dossier "donnees" complet pour tester l'application de bout
#  en bout : 2 directions, 4 familles (dont une « sans direction »),
#  des services avec et sans sous-métiers, 4 années, une année
#  verrouillée et trois comptes.
#
#  Utilisation, depuis le dossier du projet :
#      source("Demo_donnees_V4.R")
#
#  Refuse de tourner si "donnees" existe déjà : un jeu de démonstration
#  ne doit jamais se mélanger à des données réelles. Pour repartir de
#  zéro, supprimer (ou renommer) le dossier "donnees" à la main.
#
#  COMPTES CRÉÉS (mots de passe de démonstration uniquement)
#      admin   / demo-admin    administrateur
#      chef1   / demo-chef1    chef : SIP Lyon 1 + SIE Lyon / Assiette
#      chef2   / demo-chef2    chef : un seul périmètre (CF Brigade 1)
# =====================================================================

for (f in c("Moteur", "Historique", "Referentiel", "Directions", "Annees",
            "Import", "Utilisateurs", "Analyse")) {
  source(paste0(f, "_V4.R"), encoding = "UTF-8")
}

if (dir.exists(DOSSIER_DONNEES)) {
  stop('Le dossier "donnees" existe déjà : rien n\'a été créé.', call. = FALSE)
}

auteur <- "demo"

## ---- Arborescence ------------------------------------------------- ##
ref <- nouveau_referentiel()
ref <- ajouter_famille(ref, "sip", "SIP")
ref <- ajouter_service(ref, "sip", "lyon1", "SIP Lyon 1")
ref <- ajouter_service(ref, "sip", "lyon2", "SIP Lyon 2")
ref <- ajouter_service(ref, "sip", "villeurbanne", "SIP Villeurbanne")
ref <- ajouter_famille(ref, "sie", "SIE")
ref <- ajouter_service(ref, "sie", "lyon", "SIE Lyon")
ref <- ajouter_sous_metier(ref, "sie", "lyon", "assiette", "Assiette")
ref <- ajouter_sous_metier(ref, "sie", "lyon", "recouvrement", "Recouvrement")
ref <- ajouter_famille(ref, "cf", "Contrôle fiscal")
ref <- ajouter_service(ref, "cf", "brigade1", "Brigade 1")
ref <- ajouter_service(ref, "cf", "brigade2", "Brigade 2")
ref <- ajouter_famille(ref, "foncier", "Foncier")
ref <- ajouter_service(ref, "foncier", "cadastre", "Cadastre")
enregistrer_referentiel(ref, "jeu de démonstration", auteur)

## ---- Directions (Foncier reste volontairement sans direction) ----- ##
dirs <- nouvelle_liste_directions()
dirs <- ajouter_direction(dirs, "nord", "Direction Nord")
dirs <- ajouter_direction(dirs, "sud", "Direction Sud")
dirs <- assigner_famille(dirs, "nord", "sip")
dirs <- assigner_famille(dirs, "nord", "sie")
dirs <- assigner_famille(dirs, "sud", "cf")
enregistrer_directions(dirs, "jeu de démonstration", auteur)

## ---- Indicateurs, année par année --------------------------------- ##
# Même libellé "PEC nettes" partout (codes parfois différents) pour
# tester le regroupement par libellé de la Vue Direction.
config_demo <- function(pec, etp, recl, code_pec = "pec") {
  list(
    mesure(code_pec, "PEC nettes", pec, couleur = "#17548C",
           graphe_simulation = TRUE, graphe_evolution = TRUE),
    mesure("etp", "Effectif", etp, couleur = "#2C6E52", graphe_evolution = TRUE),
    mesure("recl", "Réclamations", recl, couleur = "#B5562B"),
    calcul("prod", "PEC par ETP",
           list(terme_indicateur(code_pec), terme_indicateur("etp")), c("div"),
           couleur = "#7A4B9C", pilotable = TRUE,
           graphe_simulation = TRUE, graphe_evolution = TRUE)
  )
}

set.seed(42)
perims <- lister_perimetres(ref)
annees <- c("2022", "2023", "2024", "2025")
for (k in seq_len(nrow(perims))) {
  slug <- perims$slug[k]
  base_pec <- 800 + 150 * k
  base_etp <- 8 + k
  code_pec <- if (perims$famille_id[k] == "cf") "pec_cf" else "pec"
  for (j in seq_along(annees)) {
    a <- annees[j]
    # Le Cadastre ne renseigne pas 2023 : un trou dans la série.
    if (slug == "foncier__cadastre" && a == "2023") next
    creer_annee(slug, a)
    pec  <- round(base_pec * (1 + 0.06 * (j - 1)) + rnorm(1, 0, 20))
    etp  <- base_etp + (j %/% 3)
    recl <- round(30 + rnorm(1, 0, 4))
    # Une anomalie franche, pour l'écran d'anomalies à venir.
    if (slug == "sip__lyon2" && a == "2025") recl <- 95
    enregistrer_annee(slug, a, config_demo(pec, etp, recl, code_pec),
                      "jeu de démonstration", auteur)
  }
}
# Une année verrouillée, pour tester la consultation seule.
verrouiller_annee("sip__lyon1", "2023", auteur)

## ---- Comptes ------------------------------------------------------- ##
u <- list()
u <- ajouter_utilisateur(u, "admin", "Admin Démo", "admin", "demo-admin")
u <- ajouter_utilisateur(u, "chef1", "Chef Deux Périmètres", "chef", "demo-chef1",
                         perimetres = c("sip__lyon1", "sie__lyon__assiette"),
                         onglets = c("simulation", "evolution", "direction"))
u <- ajouter_utilisateur(u, "chef2", "Chef Un Périmètre", "chef", "demo-chef2",
                         perimetres = "cf__brigade1")
enregistrer_utilisateurs(u, "jeu de démonstration", auteur)

cat("Jeu de démonstration créé dans", normalizePath(DOSSIER_DONNEES), "\n")
