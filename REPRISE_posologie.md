# Reprise du projet posologie.html (état au 07/12/2026)

À lire en entier avant toute modification. Répondre en français, de façon concise.

## Pour reprendre dans une nouvelle conversation

Le dépôt GitHub `gbversailles/Veille-du-jour` est la seule version de référence : plus besoin de joindre un zip (l'ancien `reprise_posologie.zip` du 18/11 n'est plus à jour). Écrire :

> Suite de l'appli MIPD posologie.html (dépôt gbversailles/Veille-du-jour). Clone le dépôt, lis CLAUDE.md et REPRISE_posologie.md en entier, puis `npm i jsdom@24` et `node tests/regression.js posologie.html` pour vérifier que tout passe. Ensuite je veux : …

Si la session a l'accès en écriture au dépôt, modifier et pousser directement (voir CLAUDE.md).

## Le projet en bref

- Appli d'adaptation posologique (MIPD) du labo de pharmacologie-toxicologie du CHV, réécriture JavaScript de l'ancienne appli R/Shiny basée sur posologyr. Un seul fichier HTML, tout est calculé dans le navigateur, aucune donnée envoyée.
- Publiée sur GitHub Pages, dépôt `gbversailles/Veille-du-jour` (fichiers `posologie.html`, `referentiel.html`, `template.html`). Voir CLAUDE.md pour le dépôt.
- Utilisateur : pharmacien hospitalier, l'utilise en routine pour la validation STP. Les meilleures améliorations viennent de ses retours d'usage : corriger vite, sans ajouter de fonctions non demandées.

## Architecture de posologie.html

- **Moteur** (`MoteurPK`) : simulation par exponentielle de matrice, estimation MAP (Nelder-Mead, fonction objectif identique à posologyr), incertitude par Laplace, moyenne pondérée de modèles. 1 à 3 compartiments, voie orale (F, ka, tlag), relais IV → per os, variabilité inter-occasion.
- **Convertisseur** (`ConvertisseurR`) : lit les fichiers R posologyr (format liste rxode2 ou fonction nlmixr2) collés dans des blocs `<script type="text/plain" class="modele-r" data-fichier="…">`. Aucune valeur recopiée à la main.
- **CATALOGUE** : une entrée par modèle (`fichier`, `objet`, `id`, `molecule`, `nom`, `covR` = correspondance noms R → covariables de l'appli, `reference`, `doi`, `population`, `verification`, `valide: true` si comparé à l'ancienne appli ou à posologyr).
- **MOLECULES_PK** : réglages par molécule. Clés utilisées :
  `libelle`, `classe`, `voie: 'oral'`, `covariable` (CREAT, CLCR, CRP, ALB_GL, AUCUNE), `covObligatoire` (pas de valeur par défaut, ex. CRP du voriconazole), `ymin`/`ymax` (zone), `ymaxContinu`, `ciblePic` + `residuelleMax` (aminosides, rifampicine), `tox: {res, continu}` (seuils toxiques du référentiel), `intervalles` (h, schémas proposés), `continu: false`, `dosesUnitaires` (ex. linézolide [600]), `pasDose`, `doseMin`, `doseMax: {adm, jour}` (seule la dose unitaire en discontinu est plafonnée), `clcgPoidsIdeal` (méropénème : ClCG au poids idéal de Devine), `afficherPic` (fluoroquinolones), `noteSchemas` (texte affiché, ex. dalbavancine), `fiche` (identifiant de la fiche du référentiel si différent), `cmiDefaut`, `cmiGerme`, `facteurCmi`, `unite: 'µg/L'`.
- **Ajouter un modèle** : coller le fichier R dans un nouveau bloc `modele-r`, ajouter l'entrée CATALOGUE, la molécule dans MOLECULES_PK si nouvelle, puis régénérer la liste `POSOLOGIE` (identifiant de fiche → [clé, libellé]) à l'identique dans `referentiel.html` et `template.html`.
- **Covariables manquantes** : chaque modèle prend sa valeur de référence (constante de centrage lue dans ses équations). Les champs affichent « défaut X (référence du modèle) » ; pour la créatinine, X est la créatinine qui redonne la ClCG/DFG de référence pour le patient saisi.
- `VERSION_APPLI` au format « AAAA-MM-JJ HH:MM » (affichée sous le titre « Mise à jour le … à …h… » et dans le compte-rendu) : à mettre à jour à chaque livraison, l'heure permet de vérifier que la page est rechargée.
- Saisie : dates et heures en rappel rose tant qu'elles ne sont pas modifiées à la main ni reprises dans le tableau ; dates et heures : texte et libellés « Date : » / « Heure : » en gras, cadre épais (2 px) rose tant qu'à vérifier puis noir ; libellé entier de la covariable en gras de couleur : créatinine en violet, clairance en bleu foncé (pastille et mot seul en couleur essayés puis écartés) ; règle de 3 sous le bouton « Ajouter cette dose » pour aligner la covariable et les boutons avec la saisie de concentration et un avertissement non bloquant si la valeur ressemble à l'autre (créatinine < 35 µmol/L, clairance > 180 mL/min). En tête des résultats : « T1/2 : … · AUC : … ».
- Mise en page : en une colonne (≤ 1 000 px, téléphone, tablette), ordre données → nouvelle posologie → résultats → graphique (classes `col-stp`, `o1`…`o4`). Boutons Enregistrer/Ouvrir un dossier (fichier), Exporter CSV et Effacer le tableau supprimés le 11/12 (les adaptations sauvegardées et « Effacer toutes les données », agrandi, les remplacent ; `dossierActuel` et `ouvrirDossier` restent utilisés par la sauvegarde).
- Clozapine en µg/L (zone 200–600, seuil toxique 1 000 µg/L du référentiel) : le fichier R est en mg/L, `erreurEnMgL: true` dans CATALOGUE multiplie aussi l'erreur additive par 1 000 (résultats identiques à l'ancienne saisie en mg/L).
- **Adaptations sauvegardées** (07/12/2026) : bouton « Sauvegarder l'adaptation » sous les résultats (STP et a priori), nom prérempli « JJ-MM-AAAA Molécule » que l'utilisateur complète avec les initiales du patient ; bouton « Adaptations sauvegardées » à côté du modèle (liste, recherche, Reprendre, Supprimer). Stockage : Chrome/Edge → fichiers .json dans un dossier choisi une fois par poste (File System Access, handle gardé dans IndexedDB `posologie-sauvegardes`), prévu pour le dossier partagé du labo ; autres navigateurs → IndexedDB du navigateur. Rien n'est envoyé sur internet : ne jamais stocker ces sauvegardes sur GitHub (dépôt public, données de santé ; hébergement HDS exigé). Contenu : saisie complète (`dossierActuel()`, format `dossier-posologie` v2), compte-rendu des résultats, réglages d'affichage (`CLES_AFFICHAGE`, cases du graphique). À la reprise, la saisie est remise, les résultats recalculés puis comparés au compte-rendu enregistré (bandeau vert si identiques, alerte sinon). « Ouvrir un dossier » (fichier téléchargé) reprend aussi ces sauvegardes. `window.ADAPTATION` (instantane, reprendre) sert aux tests.

## Règles d'affichage et de calcul décidées avec l'utilisateur

- Résultats STP et a priori identiques : encadré vert « Posologies proposées pour viser X », ligne « Garder la dose et adapter l'intervalle », tableau des schémas replié (cases « Voir » pour le graphique ; seule la proposition retenue la plus proche de la cible est cochée par défaut et repérée « ★ » dans l'encadré ; schémas non retenus repliés derrière « + Schémas non retenus »), « Tester une autre dose » replié (cases « Voir » décochées), « + Autres intervalles » et « Intervalle libre » (h, j ou s), détails de l'estimation repliés.
- Un schéma est retenu (règle du 11/12/2026, `accepte()`) : jamais au seuil toxique ou au-dessus ; tout résultat dans la zone thérapeutique est accepté, quelle que soit la cible (au-dessus ou en dessous ; cible à la borne haute = surdosage) ; hors zone, au moins 90 % de la cible (`TOL_BAS`, signalé en orange « un peu sous la cible (−x %) »), au-dessus de la zone seulement sous le seuil toxique (sans seuil : jusqu'à 1,25 × une cible elle-même au-dessus de la zone). Doses candidates pour chaque schéma : arrondis autour de la dose exacte + dose la plus haute et la plus basse qui restent dans la zone ; dose unitaire max respectée dès le choix. Ordre : acceptée, puis (cible dans la zone) dans la zone, puis cible atteinte, puis la plus proche de la cible. Dose/24 h au plus 3 fois celle du schéma discontinu retenu le plus économe.
- Objectif : être dans la zone thérapeutique ; la cible sert à classer les propositions retenues, de la plus proche à la plus éloignée (encadré, tableau détaillé, compte-rendu). Note des critères de sélection repliée avec les schémas non retenus (« + Schémas non retenus (n) et critères »).
- Proposition tracée par défaut (repérée par une astérisque verte dans l'encadré, « * tracée sur le graphique », et « * » dans la légende du graphique ; `R.etoile`) : rester au plus près du traitement en cours, plus simple pour les soignants — patient en continu → la perfusion continue (« reste en perfusion continue ») ; en discontinu → le schéma au même intervalle (`posologieActuelle`, « même rythme qu'actuellement ») ; si ce schéma n'est pas retenu, la proposition la plus proche de la cible. L'encadré reste classé par proximité à la cible.
- Arrondis : bêta-lactamines multiples de 500 mg en discontinu, de 1 000 mg/24 h en continu (500 mg sous 1,5 g).
- Cible préremplie à la borne basse de la zone. Sexe et cases Oui/Non jamais pré-cochés (obligatoires). Saisie par dates par défaut, dates de dose/concentration = date du jour, heures 00:00. Champs numériques acceptant point et virgule ; bornes physiologiques bloquantes.
- Résultats : alerte de plausibilité (concentration > 5 fois la prédiction de population, prélèvement pendant une perfusion courte), demi-vie et AUC, observé/prédit par prélèvement, qualité d'ajustement seulement avec ≥ 2 concentrations.
- Graphique : sous le tableau de saisie (colonne gauche), carte des données repliée après calcul, poursuite actuelle optionnelle (décochée), seuils toxiques en pointillés rouges, info-bulle multi-courbes, bouton « + 3 jours » (« + 4 sem. » pour la dalbavancine).
- Aminosides sans intervalle possible : dose unique et délai de retour sous le seuil.
- Aucun schéma retenu (hors aminosides « dose unique ») : encadré rouge ; schéma le plus proche affiché seulement s'il existe une dose non toxique et administrable (ex. linézolide per os toxique même espacé : rien n'est proposé). Aussi dans le compte-rendu.
- Fiabilité de l'estimation (`ecartObs`) : écart entre concentration mesurée et prédiction individuelle de 20 à 50 % (`SEUIL_PRUDENCE`) → phrase orange « à interpréter avec prudence » et bordure orange ; au-delà de 50 % (`SEUIL_NON_FIABLE`) → phrase rouge « estimation non fiable » et bordure rouge ; aussi dans le compte-rendu. Le tableau observé/prédit reste affiché sous la demi-vie et l'AUC (sans la parenthèse de calcul de l'AUC ni la note sur l'équilibre, retirées le 11/12).
- Nouvelle posologie STP (11/12/2026) : la section « Administration et prélèvement précis » sert d'interrupteur (refermée : schémas à l'équilibre seulement ; ouverte : dose calculée pour le prélèvement prévu). Dates de la nouvelle administration et du nouveau prélèvement préremplies au jour même.
- Mettre à l'équilibre : dose et durée de perfusion préremplies avec la première dose du tableau, 5 doses par défaut (mieux vaut trop à l'équilibre que limite).
- Graphiques : en mode précis, la nouvelle posologie continue jusqu'au bout de l'axe et une courbe grise « Sans nouvelle dose » montre l'évolution sans la nouvelle administration ; a priori, l'axe couvre au moins 3 intervalles du schéma le plus espacé (dalbavancine) ; au-delà de 10 jours, axe en jours.
- Idées écartées par l'utilisateur (ne pas reproposer) : suivi RMSE/performance prédictive, domaine de validité des modèles, information apportée par le dosage, import automatique depuis les logiciels (sources multiples), commentaires de validation générés automatiquement, banque de commentaires affichée dans l'appli (essayée puis retirée le 26/11 : jugée pas belle).

## Modèles (39) et statut

Validés (✔ = identique à l'ancienne appli ou aux tests posologyr) : amoxicilline Carlier, céfazoline, céfépime, céfotaxime, ceftazidime, ceftriaxone, pipéracilline, méropénème, imipénem, amikacine (Medellín-Garibay et Burdet, moyenne pondérée), gentamicine, tobramycine, vancomycine, dalbavancine, linézolide IV et per os, ciprofloxacine IV et per os, lévofloxacine, aripiprazole, halopéridol, ganciclovir.

À vérifier (non comparés) : amoxicilline Pressiat, sulfaméthoxazole, voriconazole IV et per os, lévétiracétam, acide mycophénolique, clozapine, olanzapine, clindamycine (transcrite de l'article), daptomycine (variances corrigées en log(CV²+1)), valproate, lamotrigine, carbamazépine, rifampicine, cloxacilline (modèle CHV, DFG MDRD), teicoplanine (transcrite de l'article Chen 2023).

## Points ouverts

- Fichiers R à corriger côté ancienne appli : Amikacine.R (facteur AINS codé en dur), Clozapine.R (sortie Ccm qui bloque posologyr faute de DVID ; terme (age-40)^0.013 à vérifier), Daptomycine.R (variances écrites en écarts-types ; add_sd 4,72 écart-type ou variance ?), Dalbavancine.R (variances), Sulfamethoxazole_oral.R (facteur 0,97 en double), Mycophenolate.R (unité de dose, modèle pédiatrique), Carbamazepine.R (pas de compartiment d'absorption).
- Réglages à confirmer par l'utilisateur : doses max et doses administrables par molécule, CMI par défaut, zones et seuils des nouvelles molécules (valproate, lamotrigine, carbamazépine, rifampicine, cloxacilline, teicoplanine, daptomycine).
- Aminosides en insuffisance rénale sévère : vérifier en routine le message « dose unique + délai ».

## Référentiel STP (referentiel.json)

- 169 fiches au 07/12/2026. Le 04/12, 28 antipsychotiques désormais dosés au CHV ont été ajoutés depuis le classeur `neuro2.xlsx` (onglet « Antipsychotiques 2 ») : `classe` Antipsychotiques, `onglet` « Antipsychotiques 2 », `dosage: 'chv'`, texte des cellules repris tel quel (colonne H → `cible`, une ligne par cellule). Dans ce classeur, une molécule va de sa ligne DCI à la DCI suivante : les lignes situées sous la spécialité appartiennent encore à la molécule du dessus.
- À trancher avec l'utilisateur : guanfacine et prométhazine sont rangées en Antipsychotiques comme dans son onglet ; la sulforidazine (métabolite de la thioridazine) n'a pas de cible.
- Après toute modification du référentiel : ouvrir toutes les fiches dans un navigateur et vérifier l'absence d'erreur JavaScript.

## Fichiers utiles (dans le dépôt)

- `posologie.html`, `referentiel.html`, `referentiel.json`, `template.html` : versions en ligne.
- `tests/regression.js` : non-régression (conversion, cas de référence céfotaxime 2 960 mg et linézolide per os 596 mg, toutes les molécules en STP et a priori, sauvegarde puis reprise identique pour toutes les molécules, cohérence des champs). À lancer après chaque modification.
- `tests/extraire_modeles.py` : `python3 tests/extraire_modeles.py posologie.html modeles` extrait les fichiers R intégrés (dossier `modeles/`, non versionné).
- `Cas_tests_simplifies.xlsx` (cas tests comparés à l'ancienne appli) : gardé hors du dépôt public, à joindre si besoin.
- `CLAUDE.md` : fiche du dépôt Veille-du-jour.
