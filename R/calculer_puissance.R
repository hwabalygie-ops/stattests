#' Calcul de puissance statistique ou d'effectif requis
#'
#' Calcule la puissance statistique a posteriori ou la taille d'echantillon
#' requise a priori pour un test t, une ANOVA ou une correlation.
#' @param type_test Type de test : "t.test", "anova" ou "correlation".
#' @param n Taille d'echantillon par groupe (laisser NULL pour calculer n requis).
#' @param taille_effet Taille d'effet attendue (d de Cohen, f de Cohen ou r).
#' @param puissance Puissance souhaitee si n = NULL (defaut : 0.80).
#' @param k Nombre de groupes (uniquement pour type_test = "anova", defaut : 3).
#' @param alpha Seuil de signification (defaut : 0.05).
#' @return Un objet de classe power.htest contenant n, taille_effet et puissance.
#' @examples
#' calculer_puissance("t.test", taille_effet = 0.5, puissance = 0.80)
#' @export
calculer_puissance <- function(type_test = c("t.test", "anova", "correlation"),
                               n = NULL, taille_effet = 0.5,
                               puissance = 0.80, k = 3, alpha = 0.05) {
  type_test <- match.arg(type_test)
  pow_arg <- if (is.null(n)) puissance else NULL
  if (type_test == "t.test") {
    res <- pwr::pwr.t.test(n = n, d = taille_effet, sig.level = alpha, power = pow_arg)
  } else if (type_test == "anova") {
    res <- pwr::pwr.anova.test(k = k, n = n, f = taille_effet, sig.level = alpha, power = pow_arg)
  } else {
    res <- pwr::pwr.r.test(n = n, r = taille_effet, sig.level = alpha, power = pow_arg)
  }
  res
}
