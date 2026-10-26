# Stratégie de publication de CafriplotsR

*Note de réflexion — octobre 2026. Archive d'une discussion de travail, pas une
décision arrêtée.*

## Contexte

Le package couvre deux usages distincts :

- **ponctuel** : exploration des données via les applications Shiny, ouvertes à
  tous grâce au compte public (« Connect as public user », piloté par
  `docs/public-access.json`, voir `inst/public-access/README.md`) ;
- **approfondi** : utilisateurs avec compte, import et gestion des données
  intégrés (workflow d'import, référentiel taxonomique, traits, recensements…).

État au moment de la réflexion : version 1.9.9xx, ~420 fonctions exportées,
37 dépendances en `Imports` (dont shiny, sf, leaflet, plotly, RPostgres),
~1 250 commits, dépôt public `umr-amap/cafriplotsR`, site pkgdown, vignettes
bilingues, ~100 fichiers de tests.

« Publier » recouvre trois choses qui peuvent suivre des logiques séparées :
la **diffusion du logiciel** (comment on l'installe / y accède), la
**publication scientifique** (ce qu'on cite) et la **communication** (comment
on en entend parler).

## 1. Diffusion : deux usages, deux produits

**Usage ponctuel → une application en ligne, sans installer R.**
Déployer `query_plots` (et éventuellement `taxonomic_match`) sur un serveur
(ShinyProxy / Shiny Server IRD, ou shinyapps.io pour démarrer), connectée au
compte public. Une URL stable devient un produit à part entière : citable,
démontrable en conférence, transmissible par mail.

**Usage approfondi → le package, diffusé via r-universe plutôt que CRAN.**

- r-universe compile des **binaires Windows et macOS** : pas besoin de Rtools,
  installation plus robuste sur connexions lentes (formations en Afrique
  centrale) qu'avec `remotes::install_github()` ;
- CRAN accepterait mal un package dont l'essentiel des exemples et tests
  dépend d'une base distante à accès restreint, avec autant de dépendances
  obligatoires ;
- installation pour l'utilisateur :

  ```r
  install.packages("CafriplotsR",
    repos = c("https://umr-amap.r-universe.dev", "https://cloud.r-project.org"))
  ```

Mise en place de r-universe (nécessite les droits *owner* sur l'organisation
GitHub `umr-amap`, sinon demande d'installation validée par un owner) :

1. créer le dépôt public `umr-amap/umr-amap.r-universe.dev` ;
2. y ajouter `packages.json` :
   ```json
   [
     { "package": "CafriplotsR", "url": "https://github.com/umr-amap/cafriplotsR" }
   ]
   ```
3. installer l'application GitHub R-universe
   (`github.com/apps/r-universe/installations/new`) sur `umr-amap`, option
   « All repositories ». Seul droit demandé : écriture des *commit statuses*.

Repli possible : univers personnel `gdauby.r-universe.dev` pointant vers le
dépôt `umr-amap` (fonctionne, mais sans coches vertes sur le dépôt et avec
une URL moins institutionnelle).
Limite : r-universe ne sert que la dernière version (pas d'archive) — la
reproductibilité passe par les releases GitHub + Zenodo.

**Plus tard, en option : un package satellite léger, éligible CRAN**,
regroupant ce qui fonctionne sans la base (appariement taxonomique, calcul
d'AGB, lecture des templates d'import). C'est la partie la plus réutilisable
hors du réseau et une porte d'entrée vers Cafriplots.

**Gain rapide** : passer une partie des dépendances shiny/leaflet/plotly en
`Suggests`, avec `rlang::check_installed()` au lancement des apps, pour
alléger l'installation de ceux qui n'utilisent que les fonctions
d'extraction.

## 2. Publication scientifique : un article central

Deux objets à présenter :

- **l'outil** : CafriplotsR et ses applications, workflow d'import,
  référentiel taxonomique, morpho-espèces une fois en place ;
- **le réseau et ses données** : couverture des parcelles, gouvernance,
  « réseau de réseaux », circuit d'accès aux données.

Viser **un article principal** présentant les deux (*Methods in Ecology and
Evolution* — rubrique Application, ou *Ecological Informatics*), sur le modèle
des articles ForestPlots.net. Levier stratégique : la **co-signature par les
responsables des réseaux contributeurs**, qui les implique et répond en
partie à la question de la pérennité (« si je meurs demain… »).
Un *data paper* séparé (*Scientific Data*, *Biodiversity Data Journal*)
pourra suivre quand une partie des données sera publiable.

**Prérequis transversal : un jeu de données de démonstration.** Petite base
SQLite livrée avec le package, ou schéma « sandbox » accessible avec le
compte public, sur lequel tournent exemples, vignettes et tests. Sans lui, le
package n'est pas évaluable de l'extérieur (relecteurs, JOSS, nouveaux
utilisateurs).

À mettre en place :

- intégration GitHub ↔ Zenodo pour un DOI à chaque release ;
- `inst/CITATION` à jour ;
- marquer la sortie publique par une **version 2.0.0**.

## 3. Hygiène du dépôt avant de l'exposer

- ranger les fichiers de travail de la racine (xlsx, `.sqlite`, csv, html,
  sql…) dans un dossier ignoré par git ; vérifier ce qui est suivi
  (`traffic_log.csv` l'était au moment de la réflexion) ;
- passer `gitleaks` (ou équivalent) sur **tout l'historique** pour vérifier
  qu'aucun identifiant n'a jamais été commité ;
- revoir le champ `Description` du DESCRIPTION : « Access is restricted »
  envoie un message de fermeture alors qu'un accès public existe ;
- *(fait, oct. 2026)* suppression d'un `Additional_repositories` inutile dans
  DESCRIPTION.

## 4. Documentation et communication par profil

Organiser le site pkgdown en trois portes d'entrée plutôt que par fonction :

- « Je veux explorer des données » → lien vers l'application en ligne ;
- « Je veux contribuer avec mes parcelles » → import, templates, formation ;
- « Je gère un réseau / des données » → gestion, droits, backbone.

Calendrier envisagé :

1. **Lancement restreint** : groupe de travail (Bruxelles) et participants de
   la formation de septembre 2026, pour lever les frictions ;
2. **Lancement public** : version 2.0.0 + application en ligne + newsletter ;
3. **Article**, une fois quelques utilisateurs extérieurs en mesure de
   témoigner.

Communication : newsletter existante, conférences (ATBC, AETFAT) avec
démonstration en direct de l'application publique, webinaires.

## Références

- R-universe — Set up your own universe : <https://docs.r-universe.dev/publish/set-up.html>
- rOpenSci — How to create your personal CRAN-like repository on R-universe :
  <https://ropensci.org/blog/2021/06/22/setup-runiverse/>
