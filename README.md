# La *Revue économique* (1950-2025), une perspective quantitative

Code et données de l'article :

> Delcey, T., Ledezma, I., Giraud, Y. et Charles, L. (2025). « La *Revue économique* (1950-2025), une perspective quantitative ». *Revue économique*, 76(3), 363-413. [doi:10.3917/reco.763.0363](https://doi.org/10.3917/reco.763.0363)

L'article analyse l'évolution de la *Revue économique* de 1950 à 2025 à l'aide d'un modèle thématique probabiliste (*structural topic model*) appliqué aux textes entiers de la revue.

L'annexe en ligne (construction de la base, code de chaque analyse, tables interactives) est archivée sur Zenodo : [doi:10.5281/zenodo.15083220](https://doi.org/10.5281/zenodo.15083220).

Ce dépôt reprend le dossier `revue_economique/` de l'ancien dépôt [tdelcey/research](https://github.com/tdelcey/research), historique compris.

## Contenu

```
revue_economique/
├── annexe.qmd             # Annexe en ligne (Quarto, HTML) : inclut les fichiers de R/
├── R/
│   ├── _paths_and_packages.R   # Packages et chemins : régler ici data_path
│   ├── _functions.R            # Fonctions communes
│   ├── cleaning_data.qmd       # Construction des tables
│   ├── stm_*.qmd               # Prétraitement des textes, choix de K, estimation des modèles
│   └── figure_*.qmd            # Figures de l'article et de l'annexe
└── data/                  # Tables publiques (métadonnées, auteurs, éditeurs, résultats du modèle)
```

## Données

Les tables de `data/` sont publiques. Les textes entiers et les citations ne peuvent pas être partagés : les scripts qui en ont besoin (`stm_*.qmd`, une partie des figures) lisent des fichiers placés hors du dépôt, dans le dossier `data_path` défini dans `R/_paths_and_packages.R`.

## Licence

Code sous licence MIT (voir `LICENSE`).
