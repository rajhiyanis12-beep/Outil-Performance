# Bugs relevés — test navigateur du 16 octobre 2026

Test des 5 parcours prévus, avec le jeu `Demo_donnees_V4.R` (comptes `admin`, `chef1`, `chef2`).
Rien n'est encore corrigé. Les numéros de ligne renvoient à `Outil_V4.R`.

## Résultat par parcours

| Parcours | Résultat |
|---|---|
| 1. Navigation par directions | OK : ajout, renommage, suppression, tuile « Sans direction », fil d'Ariane, bouton « Direction », famille créée depuis une direction auto-assignée |
| 2. Chef de service | OK : familles directes sans écran des directions ; chef à un seul périmètre directement sur ses années ; années antérieures en consultation |
| 3. Cases à cocher du tableau | OK : le clic ne sélectionne pas la ligne ; l'état enregistré survit au changement d'année, sans contamination |
| 4. Comparer les services | Fonctionne, avec les bugs 4 à 7 |
| 5. Vue Direction | OK : les deux modes, couleurs par direction, projections, bascule entre modes |

## Bugs, du plus grave au plus léger

1. ✅ **Corrigé le 16/10** (avec le bug 2) : génération de curseurs (`imposer_valeurs()`, `id_num()`/`id_sld()`) et tolérance d'un demi-pas (`mouvement_curseur()`, `pas_curseur()` dans `Moteur_V4.R`). Vérifié dans le navigateur. — **[Majeur] Les curseurs passent d'un périmètre ou d'une année à l'autre.** Pour reproduire : ouvrir SIE Lyon / Assiette 2025 (PEC nettes = 1 661), puis SIP Lyon 1 2024. Le curseur PEC nettes affiche 1 661 au lieu de la base 1 072, et la simulation est faussée sans que personne n'ait rien touché. Cause : l'observateur de synchronisation (vers la ligne 2127) lit l'ancienne position `input$sld_<id>` / `input$num_<id>` encore envoyée par le navigateur, et la prend pour un mouvement de l'utilisateur. Vider les `reactiveVal` « signature » (ligne 1511) ne suffit pas.
2. ✅ **Corrigé le 16/10.** — **[Moyen] La valeur simulée diffère de la base dès l'ouverture.** PEC par ETP : base 127,77, simulé 127,80. Le curseur arrondit sa valeur de départ à son pas, et le même observateur prend cet arrondi pour un mouvement. Même cause que le bug 1.
3. ✅ **Corrigé le 16/10** : `auteur_courant()` passé à chaque écriture, `ecrire()` affiche les échecs, `maj_ref()`/`maj_directions()` écrivent avant de mettre l'écran à jour. Vérifié : version, référentiel et verrou signés « admin » ; écriture bloquée -> message d'erreur, formulaire resté ouvert, écran inchangé. — **[Moyen] L'auteur enregistré est le compte Windows du serveur, pas l'utilisateur connecté.** L'historique affiche « rajhi » au lieu de « admin ». C'est le cas pour la configuration d'une année (lignes 1253, 3105, 3160), le référentiel (353), les directions (361) et le verrou (1272). Les comptes, eux, passent bien `session_user$u$id`. De plus, `maj_ref()` et `maj_directions()` avalent les erreurs d'écriture (`try(..., silent = TRUE)`) : un enregistrement raté passe inaperçu.
4. ✅ **Corrigé le 16/10** : `derniere_annee_renseignee()` (Analyse_V4.R) comme année par défaut ; message distinct « aucune donnée pour cette année ». — **[Moyen] « Comparer les services » : l'année par défaut est l'année civile** (ligne 3476). En 2026, aucune donnée n'existe, l'écran paraît vide, et le message affiché, « Aucun indicateur n'est coché pour l'évolution » (ligne 3517), est trompeur : la vraie cause est une année vide. L'année par défaut devrait être la dernière année renseignée.
5. ✅ **Corrigé le 16/10** : `comp_memo_selection` retient la dernière sélection de chaque famille et distingue « jamais affiché » de « tout décoché ». — **[Moyen] « Comparer les services » : un décochage complet est perdu.** Décocher tous les services d'une famille puis changer d'indicateur : la famille est entièrement recochée (lignes 3605-3606, `NULL` relu comme « rien choisi »).
6. **[Mineur] Bouton « Ajouter » orphelin** sous le sélecteur de direction quand le sélecteur de métier est vide (lignes 3497-3502).
7. **[Mineur] Deux lignes « PEC nettes » impossibles à distinguer** dans la liste des indicateurs quand deux services utilisent des codes différents. Il faudrait afficher le code.
8. **[Mineur] Des modifications non enregistrées sont perdues sans avertissement** quand on quitte une année. Le message n'existe que dans l'onglet Historique (ligne 3040).
9. **[Mineur] Année manquante reliée par une droite.** Le Cadastre n'a pas 2023 : la courbe relie 2022 à 2024 (« Comparer les services » en courbe, et Vue Direction en mode « Comparer les directions »), au lieu de la rupture visible voulue par `serie_indicateur()`.
10. **[Mineur] Pour un chef, la tuile famille affiche le nombre total de services** (« 3 services ») alors qu'il n'en voit qu'un.
11. **[Texte]** L'aide de l'évolution pluriannuelle, les lignes 2093 et 3520 disent encore « modifier l'indicateur voulu et cocher… » : ce réglage se fait désormais avec les cases du tableau. « Connecte » sans accent (ligne 200). L'aide sur les sous-métiers et les conteneurs est montrée aux chefs.
12. **[Cohérence]** Vue Direction ne coche rien par défaut, « Comparer les services » coche tout. Vue Direction propose tous les indicateurs, « Comparer » seulement ceux cochés « Évolution ».
13. **[Performance]** Ouvrir une année prend environ 5 secondes avec seulement 8 périmètres et 4 années.
    - ✅ **Lecture des versions corrigée le 16/10** : `config_annee()` ne parse plus que le fichier le plus récent (tri des noms). Mesure avec 30 versions par année (945 fichiers) : séries, agrégation et comparaison passent de **24,5 s à 2,0 s**.
    - ⏳ **Reste** : ouvrir une année prend encore environ 4 s, même la deuxième fois. La cause principale est `plotly::ggplotly()`, environ 0,4 s par graphique contre 0,05 s pour `config_annee()`, multiplié par 3 ou 4 graphiques. Piste : construire les graphiques directement avec `plot_ly()` (6 appels à `ggplotly` dans `Outil_V4.R`).
