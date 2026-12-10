#' ANOVA multi-facteurs et ANOVA sur mesures repetees
  #'
  #' Realise une ANOVA a deux facteurs avec interaction (Type II via car::Anova)
  #' ou une ANOVA sur mesures repetees (via rstatix::anova_test).
  #' @param donnees Un data.frame.
  #' @param reponse Nom de la variable dependante numerique.
  #' @param facteur1 Nom du premier facteur.
  #' @param facteur2 Nom du second facteur (pour ANOVA a 2 facteurs, optionnel).
  #' @param sujet Nom de la colonne identifiant le sujet (pour mesures repetees, optionnel).
  #' @return Un tableau de resultats ANOVA (data.frame).
  #' @examples
  #' d <- donnees_test_exemple()
  #' tester_anova_multi(d, reponse = "apres", facteur1 = "groupe", facteur2 = "sexe")
  #' @export
  tester_anova_multi <- function(donnees, reponse, facteur1, facteur2 = NULL, sujet = NULL) {
    if (!is.data.frame(donnees)) stop("'donnees' doit etre un data.frame.")
    if (!is.null(sujet)) {
      res <- rstatix::anova_test(data = donnees, dv = reponse, wid = sujet, within = facteur1)
      return(as.data.frame(rstatix::get_anova_table(res)))
    }
    if (is.null(facteur2)) {
      form <- stats::as.formula(paste(reponse, "~", facteur1))
    } else {
      form <- stats::as.formula(paste(reponse, "~", facteur1, "*", facteur2))
    }
    modele <- stats::lm(form, data = donnees)
    tab <- as.data.frame(car::Anova(modele, type = "II"))
    tab[["terme"]] <- rownames(tab)
    rownames(tab) <- NULL
    tab
  }
