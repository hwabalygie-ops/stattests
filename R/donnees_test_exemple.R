#' Jeu de donnees fictif pour tester stattests
  #'
  #' Genere un jeu de donnees complet contenant des groupes, deux facteurs,
  #' des mesures appariees (avant/apres) et des variables continues et binaires.
  #' @param n Nombre d'individus (defaut : 90).
  #' @param graine Graine aleatoire (defaut : 123).
  #' @return Un data.frame de test.
  #' @examples
  #' dim(donnees_test_exemple())
  #' @export
  donnees_test_exemple <- function(n = 90, graine = 123) {
    set.seed(graine)
    id <- seq_len(n)
    groupe <- rep(c("Controle", "Traitement_A", "Traitement_B"), length.out = n)
    sexe <- sample(c("Femme", "Homme"), n, replace = TRUE)
    avant <- round(stats::rnorm(n, mean = 50, sd = 8), 1)
    effet <- ifelse(groupe == "Controle", 0.5, ifelse(groupe == "Traitement_A", 5, 9))
    apres <- round(avant + effet + stats::rnorm(n, mean = 0, sd = 4), 1)
    predicteur <- round(apres * 0.6 + stats::rnorm(n, mean = 10, sd = 5), 1)
    guerison <- ifelse(apres > 54, 1L, 0L)
    data.frame(
      id = id, groupe = groupe, sexe = sexe,
      avant = avant, apres = apres, predicteur = predicteur, guerison = guerison,
      stringsAsFactors = FALSE
    )
  }
