# Oiseaux rares en PACA

Page web générée en R à partir d'eBird, puis republiée automatiquement par GitHub.

## 1. Essayer sur ton ordinateur

```r
install.packages(c("rmarkdown", "bslib", "dplyr", "leaflet", "reactable",
                   "crosstalk", "htmltools", "httr2", "jsonlite"))
```

## 2. Ajouter ta clé eBird et fabriquer la page

1. Connecte-toi à eBird et demande une clé : https://ebird.org/api/keygen
2. Ouvre `cle_ebird.txt`, remplace le texte par ta clé (rien d'autre), enregistre.
3. Ouvre `index.Rmd` dans RStudio et clique sur **Knit** : la page `index.html` est créée.

Ne mets jamais la clé dans un autre fichier et n'envoie jamais `cle_ebird.txt` sur GitHub.

## 3. Mettre en ligne

1. Sur GitHub, crée un dépôt **public** vide, avec `main` comme branche principale.
2. **Settings > Pages > Source** : choisis **GitHub Actions**.
3. **Settings > Secrets and variables > Actions > New repository secret** :
   nom `EBIRD_KEY`, valeur : ta clé.
4. Envoie le contenu de ce dossier, **sauf `cle_ebird.txt`**. Attention : par le site web,
   les fichiers glissés ne tiennent pas compte de `.gitignore`.
   Vérifie que `.github/workflows/mise-a-jour.yml` est bien arrivé (le dossier
   `.github` est souvent masqué). Sinon, crée-le avec **Add file > Create new file**.
5. Onglet **Actions** : le premier passage prend quelques minutes. L'adresse de la
   page s'affiche à la fin.

La page est ensuite refaite toutes les 3 heures environ. Si eBird ne répond pas,
l'ancienne version reste en ligne. GitHub peut suspendre les lancements automatiques
après 60 jours sans modification du dépôt : il suffit de les réactiver dans **Actions**.

## 4. Corriger les statuts

Tout est dans `data/statuts_paca.csv` (séparateur point-virgule, UTF-8).

| Colonne | Contenu |
|---|---|
| `nom_sci` | Nom scientifique eBird ; anciens noms séparés par une barre verticale |
| `nom_fr` | Nom affiché |
| `statut` | commun, peu commun, rare, très rare, exceptionnel |
| `statut_hiver` | Statut de décembre à février, s'il est différent ; alimente « Raretés d'hiver » |
| `sensible` | `oui` = lieu masqué et aucun point sur la carte |
| `relu` | Pour suivre ta relecture (non utilisé par le code) |
| `source` | « proposition » = à vérifier |

**Tous les statuts sont provisoires.** Les espèces absentes du tableau sortent en
bleu, « à classer ».

## 5. Règles eBird

Usage non commercial, eBird cité avec un lien, clé personnelle non partagée :
https://www.birds.cornell.edu/home/ebird-api-terms-of-use/

## 6. Passer un jour à Faune-France

Il suffira de remplacer `lire_ebird()` dans `R/fonctions.R` par une fonction qui
renvoie les mêmes colonnes, et d'adapter les mentions de source dans `index.Rmd`.
