#' Correlations et regressions (lineaire et logistique)
  #'
  #' Calcule un test de correlation (Pearson, Spearman, Kendall) ou ajuste un
  #' modele de regression lineaire (lm) ou logistique binaire (glm).
  #' @param donnees Un data.frame.
  #' @param y Nom de la variable a expliquer.
  #' @param x Nom(s) des variables explicatives.
  #' @param type Type d'analyse : "correlation", "lineaire" ou "logistique".
  #' @param methode Methode de correlation : "pearson", "spearman" ou "kendall".
  #' @return Une liste contenant le resume statistique, les coefficients et les indicateurs d'ajustement.
  #' @examples
  #' d <- donnees_test_exemple()
  #' tester_cor_reg(d, y = "apres", x = "predicteur", type = "lineaire")
  #' @export
  tester_cor_reg <- function(donnees, y, x,
                             type = c("correlation", "lineaire", "logistique"),
                             methode = c("pearson", "spearman", "kendall")) {
    if (!is.data.frame(donnees)) stop("'donnees' doit etre un data.frame.")
    type <- match.arg(type)
    methode <- match.arg(methode)
    if (type == "correlation") {
      ct <- stats::cor.test(donnees[[y]], donnees[[x[1]]], method = methode)
      return(list(
        methode = methode,
        estimation = round(unname(ct[["estimate"]]), 4),
        p_value = round(ct[["p.value"]], 4)
      ))
    }
    form <- stats::as.formula(paste(y, "~", paste(x, collapse = " + ")))
    if (type == "lineaire") {
      mod <- stats::lm(form, data = donnees)
      sm <- summary(mod)
      return(list(
        type = "Regression lineaire",
        coefficients = round(as.data.frame(sm[["coefficients"]]), 4),
        r2 = round(sm[["r.squared"]], 4),
        r2_ajuste = round(sm[["adj.r.squared"]], 4)
      ))
    } else {
      mod <- stats::glm(form, data = donnees, family = stats::binomial())
      sm <- summary(mod)
      coefs <- as.data.frame(sm[["coefficients"]])
      coefs[["odds_ratio"]] <- round(exp(coefs[["Estimate"]]), 4)
      return(list(
        type = "Regression logistique",
        coefficients = round(coefs, 4),
        aic = round(stats::AIC(mod), 2)
      ))
    }
  }
