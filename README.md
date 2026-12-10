# Outils de pilotage — DRFiP du Rhône

Ce dépôt réunit deux outils, chacun dans son dossier :

| Dossier | Outil | État |
|---|---|---|
| [`outil-performance/`](outil-performance/) | **Outil de pilotage de la performance** : simulation, évolution pluriannuelle, prévision et comparaison des services (application R Shiny) | opérationnel (V4) |
| [`outil-calcul/`](outil-calcul/) | **Outil de calcul d'indicateurs** : remonte les formules d'un classeur Calc (`.ods`) et produit des fichiers prêts à importer dans l'outil de performance | opérationnel (V2) |

Les deux outils sont indépendants : chacun se lance depuis son propre dossier et garde ses propres données. Le lien entre eux est un fichier `.ods` : l'outil de calcul l'exporte, l'outil de performance l'importe.

---

## Sommaire

1. [Prérequis](#1-prérequis)
2. [Outil de performance : installation et lancement](#2-outil-de-performance--installation-et-lancement)
3. [Outil de performance : fonctionnement](#3-outil-de-performance--fonctionnement)
4. [Outil de performance : architecture du code](#4-outil-de-performance--architecture-du-code)
5. [Outil de performance : stockage des données](#5-outil-de-performance--stockage-des-données)
6. [Outil de performance : tests](#6-outil-de-performance--tests)
7. [Outil de calcul d'indicateurs](#7-outil-de-calcul-dindicateurs)
8. [Limites connues et sécurité](#8-limites-connues-et-sécurité)

---

## 1. Prérequis

### Logiciels

| Outil | Version | Rôle |
|---|---|---|
| **R** | 4.6.1 testée (une version 4.x récente devrait convenir) | langage de l'application |
| **RStudio** | recommandé, pas obligatoire | ouvrir, lancer et modifier les fichiers |
| **Git** | facultatif | récupérer le dépôt et suivre les versions |
| Un navigateur récent | Edge, Firefox ou Chrome | afficher l'application |

L'outil a été développé et testé sous **Windows 11**. Il ne dépend d'aucun service extérieur ni d'aucune base de données : tout est stocké dans des fichiers JSON (voir §5).

### Paquets R

| Paquet | Version testée | Obligatoire | Rôle |
|---|---|---|---|
| `shiny` | 1.14.0 | oui | l'application web |
| `plotly` | 4.12.1 | oui | les graphiques interactifs |
| `DT` | 0.34.0 | oui | les tableaux |
| `jsonlite` | 2.0.0 | oui | lecture et écriture des fichiers de données |
| `colourpicker` | 1.3.0 | oui | le choix des couleurs des courbes |
| `digest` | 0.6.39 | oui | le hachage des mots de passe |
| `readODS` | 2.3.6 | non pour l'outil de performance, oui pour l'outil de calcul | lecture et écriture des fichiers `.ods` (LibreOffice Calc) ; sans lui, l'outil de performance n'accepte que l'import par collage |
| `bslib` | 0.12.0 | outil de calcul | la mise en page de l'outil de calcul |
| `xml2` | 1.6.0 | outil de calcul | la lecture des formules à l'intérieur du `.ods` |
| `zip` | 3.0.2 | non | l'outil de calcul regroupe plusieurs classeurs dans un `.zip` ; sans lui, il utilise le programme `zip` du poste s'il existe |

`htmltools`, `stats`, `utils` et `grDevices` sont aussi utilisés, mais ils arrivent avec R et `shiny`.

Installation en une fois, dans la console R :

```r
install.packages(c("shiny", "plotly", "DT", "jsonlite", "colourpicker", "digest", "readODS",
                   "bslib", "xml2", "zip"))
```

> **Poste administré :** si le lancement échoue avec un message du type *« Une stratégie de contrôle d'application a bloqué ce fichier »* (souvent sur `httpuv.dll`), c'est Windows (Smart App Control ou une stratégie du service informatique) qui bloque une bibliothèque du paquet. Le code n'y est pour rien : il faut faire autoriser le dossier des paquets R par le service informatique.

---

## 2. Outil de performance : installation et lancement

### Récupérer le dépôt

```powershell
git clone https://github.com/rajhiyanis12-beep/Outil-Performance.git
```

Ou bien : bouton **Code → Download ZIP** sur GitHub, puis décompresser.

### Lancer l'application

**Depuis RStudio :**

1. Ouvrir `outil-performance/Outil_V4.R`.
2. Menu **Session → Set Working Directory → To Source File Location**.
3. Cliquer sur **Run App**.

**Depuis la console R**, en partant de la racine du dépôt :

```r
shiny::runApp("outil-performance/Outil_V4.R")
```

`runApp()` se place lui-même dans le dossier de l'application : les autres fichiers `*_V4.R` et le dossier `donnees/` sont donc trouvés sans réglage supplémentaire.

**Pour que des collègues y accèdent depuis le réseau** (le poste sert alors de serveur) :

```r
shiny::runApp("outil-performance/Outil_V4.R", host = "0.0.0.0", port = 3838)
```

Les collègues ouvrent ensuite `http://<nom-ou-IP-du-poste>:3838`. Le pare-feu du poste doit laisser passer le port 3838, ce qui demande souvent l'accord du service informatique.

### Premier lancement

- S'il n'existe encore **aucun compte**, l'application propose de **créer le premier administrateur**. Ce compte crée ensuite les autres depuis l'écran « Gestion des utilisateurs ».
- Le dossier `outil-performance/donnees/` est créé automatiquement à la première écriture.

### Jeu de démonstration

Pour tout essayer sans données réelles, depuis le dossier `outil-performance/` :

```r
setwd("outil-performance")      # si la console est à la racine du dépôt
source("Demo_donnees_V4.R")
```

Le script crée un dossier `donnees/` avec 2 directions, 4 familles (dont une sans direction), des services avec et sans sous-métiers, 4 années (dont une verrouillée) et trois comptes :

| Compte | Mot de passe | Rôle |
|---|---|---|
| `admin` | `demo-admin` | administrateur |
| `chef1` | `demo-chef1` | chef de service, deux périmètres |
| `chef2` | `demo-chef2` | chef de service, un seul périmètre |

Le script **refuse de tourner si `donnees/` existe déjà**, pour ne jamais mélanger démonstration et données réelles. Pour repartir de zéro, renommer ou supprimer ce dossier à la main.

---

## 3. Outil de performance : fonctionnement

### Organisation métier

Les services de la DRFiP sont rangés dans une arborescence :

```
Direction  →  Famille de métier  →  Service  →  Sous-métier (facultatif)  →  Année
```

- **Familles d'origine :** SGC, SIE, SIP, CF, Foncier. Chaque famille se divise en services, eux-mêmes parfois en sous-métiers.
- **Direction :** c'est une étiquette posée sur des familles, pas un niveau de plus dans l'arbre. Une famille appartient à une seule direction. Une famille non rangée apparaît dans la catégorie **« Sans direction »**. Supprimer une direction ne supprime aucune famille.
- Un **périmètre** est la feuille de l'arbre (un service, ou un sous-métier s'il y en a). Chaque périmètre a ses propres années et ses propres indicateurs.

### Comptes et rôles

| Rôle | Ce qu'il voit | Ce qu'il modifie |
|---|---|---|
| **admin** | tout | tout : arborescence, directions, indicateurs, années, comptes, verrous |
| **chef** (chef de service) | uniquement ses périmètres, sans passer par l'écran des directions | la **dernière année** de ses périmètres ; les années antérieures sont en consultation seule |

Chaque compte porte aussi la liste des onglets qu'il peut voir (Simulation, Évolution, Indicateurs, Historique, Vue Direction). Un admin voit toujours tout.

Les mots de passe sont hachés (SHA-256 avec un sel propre à chaque compte) : ils ne sont jamais stockés en clair.

### Navigation

```
Accueil → Directions → Familles → Services → Sous-métiers → Années → Outil
```

- Le **fil d'Ariane**, en haut, permet de remonter à tout moment.
- Un chef qui n'a qu'un seul périmètre arrive directement sur ses années.
- Le bouton **« Actualiser »** relit l'arborescence, les directions et l'année en cours : utile quand plusieurs personnes travaillent sur les mêmes fichiers.
- L'accueil donne aussi accès à trois écrans transversaux : **Gestion des utilisateurs** (admin), **Comparer les services** et **Vue Direction**.

### Les indicateurs

Un indicateur est de l'une de deux natures :

- **Mesure** : une valeur saisie (par exemple un nombre de dossiers traités, un nombre d'ETP).
- **Calcul** : une chaîne de **termes** (d'autres indicateurs ou des constantes) reliés par des **opérations** (`+`, `−`, `×`, `÷`). Exemple : *PEC par ETP = PEC nettes ÷ ETP*.

**Règle importante : le calcul se fait strictement de gauche à droite**, sans priorité des opérations ni parenthèses. `A + B × C` se calcule comme `(A + B) × C`. Pour imposer un autre ordre, créer un **indicateur intermédiaire** (par exemple `BC = B × C`), puis l'utiliser comme terme (`A + BC`). Ce choix est volontaire : chaque étape intermédiaire porte un nom et reste lisible.

Un calcul peut être déclaré **pilotable** : on peut alors **viser une valeur**. L'outil inverse le calcul pour trouver la valeur que doit prendre un terme afin d'atteindre la cible (par exemple : combien de PEC nettes faut-il pour atteindre 130 PEC par ETP ?). L'outil signale les cas sans solution (par exemple `0 ÷ x = 5`).

### L'écran d'une année : les onglets

| Onglet | Contenu |
|---|---|
| **Simulation** | des curseurs sur les indicateurs saisis ; tous les calculs se mettent à jour en direct, et des barres comparent la base et la valeur simulée. Carte « Viser une valeur » pour les calculs pilotables. Une simulation ne modifie pas les données enregistrées. |
| **Évolution** | la courbe pluriannuelle des indicateurs cochés « Évolution », une couleur par indicateur, avec la **prévision N+1 en pointillé** |
| **Indicateurs et calculs** | le tableau des indicateurs (création, modification, suppression), avec les cases **Simulation** et **Évolution** qui choisissent les graphiques affichés ; l'**import** de données |
| **Historique** | toutes les versions enregistrées de l'année ; on peut en **restaurer** une (la restauration crée elle-même une nouvelle version, rien n'est détruit) |

Un **bandeau** signale les modifications non enregistrées avant de quitter l'année.

### Import de données

Dans l'onglet « Indicateurs et calculs », deux façons d'alimenter une année :

1. **Collage** depuis un tableur, colonnes séparées par des tabulations :
   - 2 colonnes : `libellé | valeur` (mise à jour des valeurs) ;
   - 3 colonnes ou plus : `libellé | code | contenu`, le contenu étant un nombre ou une formule utilisant des codes existants.
2. **Fichier `.ods`** (LibreOffice Calc), avec le choix de la feuille. Les formules Calc sont décomposées en étapes intermédiaires (voir la règle « gauche à droite » plus haut).

Un **aperçu** s'affiche avant toute application. Si un libellé ressemble à un indicateur existant, l'outil avertit d'une **faute de frappe probable** ; il ne fusionne ni ne corrige rien de lui-même. Les formules sont lues sans `eval()` : aucun texte importé ne peut exécuter de code R.

### Analyse et prévision

- **Prévision N+1** : régression linéaire sur les années disponibles, avec un intervalle de prédiction à 80 % et une fiabilité annoncée. Pas de prévision pour une série de moins de 2 années. Une droite par série.
- **Variations inhabituelles** (écran des années, sous l'évolution) : détection sur tous les indicateurs du service, sur la période choisie, avec deux signaux : une variation au-delà d'un seuil réglable (30 % par défaut) et un second avis statistique (écart interquartile, IQR). Les points concernés sont entourés de rouge sur la courbe. Aucun code couleur vert ou rouge : le sens d'une variation dépend de l'indicateur.
- **Années manquantes** : une année absente laisse un trou dans la courbe au lieu d'être reliée par une droite.

### Comparer les services

- Sélection des services regroupée **par direction puis par famille**, avec des raccourcis « Ajouter toute une direction » et « Ajouter tout un métier ».
- **Barres** pour une année, **courbes** sur plusieurs années (avec prévision en pointillé), une couleur par service.
- Écarts à la **moyenne** et à la **médiane** dès 2 services.
- L'année proposée par défaut est la dernière année renseignée.

### Vue Direction

Deux modes :

- **Un seul regroupement** : somme ou moyenne d'un indicateur sur les périmètres cochés. Les indicateurs sont rapprochés par leur **libellé**, pas par leur code : deux services qui codent différemment le même indicateur sont bien additionnés.
- **Comparer les directions** : un agrégat par direction (plus « Sans direction »), une couleur par direction, avec projections.

### Verrouillage d'une année

Un admin peut **verrouiller** une année déjà restituée : elle reste entièrement consultable, mais tous les boutons de modification disparaissent et l'enregistrement est refusé. C'est un garde-fou contre la fausse manœuvre, pas une sécurité : quelqu'un qui a accès au dossier `donnees/` peut retirer le verrou.

---

## 4. Outil de performance : architecture du code

Seul `Outil_V4.R` contient du Shiny. Tous les autres fichiers sont de la **logique pure**, testable dans la console R sans lancer l'application.

| Fichier | Rôle | Auto-test |
|---|---|---|
| `Moteur_V4.R` | calcul des indicateurs (mesures, calculs, termes, opérations), inversion « viser une valeur », couleurs | `tester_moteur()` |
| `Historique_V4.R` | sauvegarde versionnée de la configuration, relecture défensive, comparaison de versions | `tester_historique()` |
| `Referentiel_V4.R` | arborescence famille → service → sous-métier, identifiants (slugs), verrou d'année ; définit `DOSSIER_DONNEES` | `tester_referentiel()` |
| `Directions_V4.R` | directions (étiquette sur des familles), persistance versionnée | `tester_directions()` |
| `Annees_V4.R` | lien périmètre / année / versions, séries pluriannuelles, droits de modification | `tester_annees()` |
| `Import_V4.R` | import par collage ou fichier `.ods`, lecture sûre des formules | `tester_import()` |
| `Utilisateurs_V4.R` | comptes, rôles, onglets autorisés, mots de passe | `tester_utilisateurs()` |
| `Analyse_V4.R` | projection de tendance, anomalies, comparaison de périmètres, agrégation | `tester_analyse()` |
| `Outil_V4.R` | l'application Shiny : écrans, navigation, graphiques | aucun (vérifier avec `parse()`) |
| `Demo_donnees_V4.R` | création du jeu de démonstration | — |
| `BUGS.md` | journal des bugs relevés en navigateur et de leurs corrections | — |

`Outil_V4.R` charge les modules dans cet ordre (l'ordre compte : chaque module s'appuie sur les précédents) :

```
Moteur → Historique → Referentiel → Directions → Annees → Import → Utilisateurs → Analyse
```

Principes suivis dans le code :

- **Une règle, un seul endroit**, dans un module testable plutôt que dans l'application.
- **Tout fichier relu est traité comme non fiable** : chaque champ manquant reçoit une valeur par défaut, et les anciens formats restent lisibles.
- Graphiques en `plotly` direct (`plot_ly()`), sans `ggplot2`, pour garder des curseurs fluides.
- Commentaires et textes d'interface en français ; les valeurs techniques (chemins, identifiants, noms de colonnes) restent **sans accent**.

---

## 5. Outil de performance : stockage des données

Tout est stocké dans des **fichiers JSON**, sous `outil-performance/donnees/` :

```
donnees/
├── versions_referentiel/    arborescence famille → service → sous-métier (une version par fichier)
├── versions_directions/     directions
├── versions_utilisateurs/   comptes
└── perimetres/
    └── <famille>__<service>[__<sous-metier>]/
        └── <année>/
            └── versions/    une configuration JSON par enregistrement (config-<date>-<heure>.json)
```

- Une année **verrouillée** est signalée par un fichier témoin dans son dossier.
- **Rien n'est jamais écrasé.** Chaque enregistrement crée un nouveau fichier horodaté à la milliseconde, signé du compte connecté. Restaurer une ancienne version crée une nouvelle version.
- Pour **sauvegarder** l'outil, il suffit de copier le dossier `donnees/`.
- **`donnees/` est exclu de Git** (`.gitignore`) : les données réelles ne doivent jamais être publiées sur GitHub.

---

## 6. Outil de performance : tests

Après toute modification d'un module, depuis le dossier `outil-performance/` :

```r
for (f in c("Moteur", "Historique", "Referentiel", "Directions",
            "Annees", "Import", "Utilisateurs", "Analyse")) {
  source(paste0(f, "_V4.R"), encoding = "UTF-8")
}
tester_moteur(); tester_historique(); tester_referentiel(); tester_directions()
tester_annees(); tester_import(); tester_utilisateurs(); tester_analyse()
parse("Outil_V4.R", encoding = "UTF-8")   # doit passer sans erreur
```

Résultat attendu : **487 vérifications réussies** (moteur 85, historique 34, référentiel 58, directions 24, années 63, import 65, utilisateurs 65, analyse 93). Sans `readODS`, les 9 tests `.ods` sont sautés (478).

Les tests ne touchent jamais au vrai dossier `donnees/` : ils travaillent dans des dossiers temporaires.

L'interface (`Outil_V4.R`) n'a pas de test automatique : les parcours vérifiés à la main dans le navigateur sont décrits dans `outil-performance/BUGS.md`.

---

## 7. Outil de calcul d'indicateurs

Fichier unique : `outil-calcul/Calcul_V2.R` (application R Shiny, ~1 470 lignes).

### À quoi il sert

Les indicateurs des services sont souvent tenus dans des classeurs LibreOffice Calc, où chaque indicateur calculé est une formule qui dépend d'autres cellules. L'outil :

1. lit un classeur `.ods` **avec ses formules** (pas seulement les valeurs affichées) ;
2. pour un **indicateur objectif** choisi, remonte toutes les formules dont il dépend et affiche le **déroulé complet du calcul** : données de départ, constantes, étapes dans l'ordre où il faut les calculer ;
3. **convertit** ce déroulé en tableau d'import pour l'outil de performance, en réécrivant les formules pour un calcul de gauche à droite (voir §3, « Les indicateurs ») ;
4. peut **générer en lot** un tableau par service et par année.

### Lancement

Prérequis : ceux du §1 (`shiny`, `bslib`, `xml2`, `readODS`, et `zip` conseillé).

**Depuis RStudio :** ouvrir `outil-calcul/Calcul_V2.R`, puis cliquer sur **Run App**.

**Depuis la console R**, à la racine du dépôt :

```r
shiny::runApp("outil-calcul/Calcul_V2.R")
```

Les fichiers déposés peuvent peser jusqu'à 50 Mo.

### Les données d'entrée

Deux sources, au choix dans le panneau de gauche :

- **Fichier isolé** : un classeur `.ods` déposé avec le bouton « Parcourir… ».
- **Dossier data** : un dossier `data/` **à côté de `Calcul_V2.R`** (donc `outil-calcul/data/`), avec **un classeur par métier** :

  ```
  outil-calcul/data/
  ├── SIP.ods        un classeur par métier (le nom du fichier = le métier)
  ├── SIE.ods
  └── SGC/
      └── SGC.ods    les sous-dossiers sont aussi explorés
  ```

  Le dossier est relu automatiquement toutes les 3 secondes : un fichier ajouté ou modifié apparaît sans relancer l'application. Le champ « Dossier data » affiche le chemin réellement exploré, ce qui aide si le dossier n'est pas trouvé. Les fichiers de verrouillage de LibreOffice (`~…`) sont ignorés.

**Organisation attendue d'un classeur :**

- **une feuille par année** (le nom de la feuille est l'année proposée) ;
- **une ligne d'en-tête** avec les noms des indicateurs (proposée automatiquement : la première ligne remplie, modifiable) ;
- **une ligne par service** ;
- à gauche, des **colonnes d'identification** (département, direction, service…), puis les colonnes d'indicateurs.

La **première colonne d'indicateurs** est détectée pour chaque année : c'est la colonne qui suit la dernière colonne majoritairement textuelle. Elle peut aussi être imposée à la main (« Première colonne d'indicateurs »). Les colonnes d'identification et l'indicateur objectif sont retrouvés **par leur nom** d'une année à l'autre, pas par leur position : une colonne qui se déplace ne casse rien.

> `outil-calcul/data/` est exclu de Git (`.gitignore`), comme `donnees/` : les classeurs réels ne doivent pas être publiés.

### Utilisation pas à pas

1. Choisir la **source**, le **métier** et cocher une ou plusieurs **années**. La première année cochée sert de référence pour l'affichage.
2. Choisir les **colonnes identifiant le service** (par exemple « Service »), puis un ou plusieurs **services**. Le premier service choisi est celui affiché dans les onglets d'analyse.
3. Choisir l'**indicateur objectif**.
4. Lire le résultat dans les onglets, puis exporter.

### Les onglets

| Onglet | Contenu |
|---|---|
| **Déroulé des calculs** | les données de départ, les constantes (nombres écrits dans les formules), puis les étapes de calcul dans l'ordre, chacune avec sa formule en codes et en noms, et son résultat. Bouton « Exporter le déroulé (CSV) ». |
| **Arbre** | l'arbre des dépendances, de l'objectif jusqu'aux données saisies. Signale les **références circulaires** et les calculs « détaillés plus haut ». |
| **Codes des indicateurs** | la table de correspondance : chaque colonne d'indicateur reçoit un code automatique `a`, `b`, …, `z`, `aa`, `ab`…, puis les constantes à la suite |
| **Tableaux générés** | le résultat de « Générer les tableaux d'import » : un tableau par service et par année, la liste de ce qui n'a pas pu être généré, et le téléchargement (un classeur par année, une feuille par service ; un `.zip` si plusieurs années) |
| **Export vers Espace Performance** | le tableau d'import pour le service et l'objectif affichés, avec ses options, un contrôle de cohérence et le téléchargement `.ods` |

### Ce que comprend l'outil dans les formules Calc

- Références de cellules (`C2`, `$B$2`), vers une autre feuille (`Parametres.B1`), et plages.
- Opérations `+`, `−`, `×`, `÷`, parenthèses, signe moins, pourcentage (`%`).
- `SOMME()` / `SUM()`, dépliée en additions (plages de 50 cellules au plus).
- Une petite plage (50 cellules au plus) est détaillée cellule par cellule dans le déroulé ; une plus grande reste un seul bloc.

Toute autre fonction (`SI`, `MOYENNE`, `ARRONDI`…), la puissance (`^`) ou une plage hors d'une `SOMME` ne peut pas être convertie : la ligne est alors exportée avec sa **valeur figée** (le résultat affiché dans Calc), et la colonne « Remarque » donne la raison et la formule d'origine.

### La conversion vers l'outil de performance

L'outil de performance calcule **de gauche à droite, sans priorité** ; Calc respecte les priorités. Chaque formule est donc réécrite. Quand l'élément de droite d'une opération est lui-même un calcul, il devient un **indicateur intermédiaire** :

```
Calc :              i = g * p + h * q
Outil de perf. :    j = h x q            (étape intermédiaire)
                    i = g x p + j
```

Format produit (3 colonnes, celui de l'import `.ods` de l'outil de performance) :

| Libellé | Code | Valeur ou Calcul |
|---|---|---|
| Traités | a | 1250 |
| Heures | b | 310 |
| Traités par heure | c | a / b |

Corrections automatiques, signalées dans la colonne « Remarque » de l'aperçu :

- une valeur absente est remplacée par `0` ;
- une formule réduite à un seul terme devient `terme + 0` (l'import exige une alternance terme / opérateur) ;
- deux libellés identiques sont rendus uniques (l'import rapproche les lignes par libellé).

**Options de l'export :**

| Option | Effet |
|---|---|
| Préfixe des codes | ajoute des lettres devant chaque code (`sc` → `sca`, `scb`…), pour éviter les collisions avec des codes existants |
| Exporter les nombres des formules comme constantes | chaque nombre écrit dans une formule devient un indicateur à part ; sinon il reste écrit dans le calcul |
| Réattribuer les codes dans l'ordre du calcul | renumérote `a`, `b`, `c`… dans l'ordre des lignes |
| Réduire au minimum d'indicateurs | fusionne les formules identiques, supprime les simples recopies et les lignes devenues inutiles ; les retraits sont listés dans « Indicateurs retirés ». Les valeurs saisies ne sont jamais fusionnées. |
| Retirer les indicateurs qui valent zéro | retire les termes nuls des additions et soustractions (jamais d'une multiplication ou d'une division) |
| Ordre des lignes | « Ordre de calcul » (recommandé : chaque code est défini avant d'être utilisé) ou « Par code » |
| Lignes à exporter | cocher ou décocher des lignes à la main |

La colonne **Contrôle** vérifie chaque ligne : code manquant, code défini plus bas, formule incomplète ou contenu vide. Un bandeau vert confirme que tous les calculs sont complets.

### Importer le résultat dans l'outil de performance

Dans l'outil de performance : ouvrir le périmètre et l'année, onglet **Indicateurs et calculs**, import d'un fichier `.ods`, choisir la feuille (une par service dans un classeur généré en lot), vérifier l'aperçu, puis appliquer (voir §3, « Import de données »).

### Tests

L'outil de calcul n'a pas encore de fonction d'auto-test. Vérification minimale après une modification :

```r
parse("outil-calcul/Calcul_V2.R", encoding = "UTF-8")   # doit passer sans erreur
```

puis un essai sur un classeur connu, en comparant le résultat de l'étape finale du déroulé avec la valeur affichée dans Calc.

---

## 8. Limites connues et sécurité

- **Pas de HTTPS** dans le lancement décrit ici : le serveur Shiny informel convient pour un usage interne de test. Une mise en production doit passer par un serveur avec HTTPS (par exemple Shiny Server derrière un proxy).
- **Stockage en fichiers** : adapté à quelques utilisateurs simultanés. Une migration vers **PostgreSQL** est envisagée pour la production ; le format « un fichier par version » est conçu pour la faciliter.
- **Accès réseau des collègues** : dépend de l'ouverture du port 3838 sur le pare-feu du poste serveur.
- `Outil_V4.R` est volumineux (~4 700 lignes) ; un découpage en modules Shiny par écran est prévu, sans urgence.

### Pistes d'évolution

- Fiche d'identité par service (effectif, etc.).
- Conseils automatiques selon les résultats.
- Méthodes de calcul de la performance propres à chaque famille de métier.
