# stattests

Choix automatique et execution des tests statistiques sous R (apparies, ANOVA multi-facteurs, correlations, regressions, post-hoc, taille d'effet et puissance).

## Installation

```r
# install.packages("remotes")
remotes::install_github("hwabalygie-ops/stattests")
```

## Exemple rapide

```r
library(stattests)

d <- donnees_test_exemple(n = 90, graine = 123)
choisir_test("continue", "categorielle", nb_groupes = 3, normal = FALSE)
tester_apparies(d[["avant"]], d[["apres"]])
tester_anova_multi(d, "apres", "groupe", "sexe")
```

## Updating / Mise a jour

```r
remotes::install_github("hwabalygie-ops/stattests", upgrade = "never")
packageVersion("stattests")
verifier_mise_a_jour()
```
