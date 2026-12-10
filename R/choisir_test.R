#' Aide au choix automatique du test statistique adapte
  #'
  #' Recommande le test statistique approprie selon le type des variables,
  #' le nombre de groupes, l'appariement et la normalite des distributions.
  #' @param type_y Type de la variable dependante : "continue" ou "categorielle".
  #' @param type_x Type de la variable explicative : "aucune", "categorielle" ou "continue".
  #' @param nb_groupes Nombre de groupes a comparer (defaut : 2).
  #' @param apparie Logique indiquant si les observations sont appariees (defaut : FALSE).
  #' @param normal Logique indiquant si la normalite est respectee (defaut : TRUE).
  #' @return Une liste nommee avec test_recommande, alternative_non_param et justification.
  #' @examples
  #' choisir_test("continue", "categorielle", nb_groupes = 3, normal = FALSE)
  #' @export
  choisir_test <- function(type_y = c("continue", "categorielle"),
                           type_x = c("categorielle", "continue", "aucune"),
                           nb_groupes = 2, apparie = FALSE, normal = TRUE) {
    type_y <- match.arg(type_y)
    type_x <- match.arg(type_x)
    if (type_y == "continue" && type_x == "categorielle") {
      if (nb_groupes == 2 && !apparie) {
        rec <- if (normal) "Test t de Welch (t.test)" else "Test de Mann-Whitney-Wilcoxon (wilcox.test)"
        alt <- "Test de Mann-Whitney-Wilcoxon"
        just <- "Comparaison de 2 groupes independants sur une variable continue."
      } else if (nb_groupes == 2 && apparie) {
        rec <- if (normal) "Test t apparie (t.test(..., paired = TRUE))" else "Test des rangs signes de Wilcoxon (wilcox.test(..., paired = TRUE))"
        alt <- "Test des rangs signes de Wilcoxon"
        just <- "Comparaison de 2 mesures appariees sur les memes individus."
      } else if (nb_groupes >= 3 && !apparie) {
        rec <- if (normal) "ANOVA a un facteur / Welch (oneway.test)" else "Test de Kruskal-Wallis (kruskal.test)"
        alt <- "Test de Kruskal-Wallis"
        just <- "Comparaison de 3 groupes ou plus independants."
      } else {
        rec <- if (normal) "ANOVA a mesures repetees (rstatix::anova_test)" else "Test de Friedman (friedman.test)"
        alt <- "Test de Friedman"
        just <- "Comparaison de 3 mesures ou plus appariees."
      }
    } else if (type_y == "continue" && type_x == "continue") {
      rec <- if (normal) "Correlation de Pearson / Regression lineaire (lm)" else "Correlation de Spearman (cor.test)"
      alt <- "Correlation de Spearman"
      just <- "Relation entre deux variables quantitatives continues."
    } else if (type_y == "categorielle" && type_x == "categorielle") {
      if (apparie) {
        rec <- "Test de McNemar (mcnemar.test)"
        alt <- "Test exact binomial"
        just <- "Comparaison de proportions sur donnees appariees."
      } else {
        rec <- "Test du Khi-deux (chisq.test) ou exact de Fisher (fisher.test)"
        alt <- "Test exact de Fisher"
        just <- "Association entre deux variables categorielles independantes."
      }
    } else {
      rec <- "Regression logistique binaire (glm(..., family = binomial))"
      alt <- "Test de Mann-Whitney sur le predicteur"
      just <- "Prediction d'une variable binaire par une variable continue."
    }
    list(test_recommande = rec, alternative_non_param = alt, justification = just)
  }
