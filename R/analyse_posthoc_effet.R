#' Comparaisons multiples post-hoc et taille d'effet
#'
#' Realise les comparaisons deux a deux apres une ANOVA (Tukey) ou un test
#' non parametrique (Wilcoxon avec correction de Benjamini-Hochberg), et calcule
#' la taille d'effet (eta carre).
#' @param donnees Un data.frame.
#' @param reponse Nom de la variable numerique.
#' @param groupe Nom de la variable de groupe.
#' @param parametrique Logique (defaut : TRUE pour Tukey et eta2, FALSE pour Wilcoxon).
#' @return Une liste avec comparaisons (data.frame) et taille_effet (data.frame).
#' @examples
#' d <- donnees_test_exemple()
#' analyse_posthoc_effet(d, "apres", "groupe")
#' @export
analyse_posthoc_effet <- function(donnees, reponse, groupe, parametrique = TRUE) {
  if (!is.data.frame(donnees)) stop("'donnees' doit etre un data.frame.")
  form <- stats::as.formula(paste(reponse, "~", groupe))
  if (parametrique) {
    aov_mod <- stats::aov(form, data = donnees)
    tk <- as.data.frame(stats::TukeyHSD(aov_mod)[[1]])
    tk[["comparaison"]] <- rownames(tk); rownames(tk) <- NULL
    eff <- as.data.frame(effectsize::eta_squared(aov_mod))
  } else {
    pw <- stats::pairwise.wilcox.test(donnees[[reponse]], donnees[[groupe]], p.adjust.method = "BH")
    tk <- as.data.frame(as.table(pw[["p.value"]]))
    tk <- tk[!is.na(tk[["Freq"]]), ]
    names(tk) <- c("groupe1", "groupe2", "p_ajustee")
    eff <- as.data.frame(rstatix::kruskal_effsize(donnees, form))
  }
  list(comparaisons = tk, taille_effet = eff)
}
