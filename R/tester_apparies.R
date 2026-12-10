#' Tests statistiques sur donnees appariees (avant / apres)
  #'
  #' Compare deux mesures appariees en choisissant automatiquement entre le test t
  #' apparie et le test de Wilcoxon selon la normalite des differences.
  #' @param x Vecteur numerique (mesure 1).
  #' @param y Vecteur numerique (mesure 2, meme longueur que x).
  #' @param alpha Seuil de signification (defaut : 0.05).
  #' @return Une liste contenant test_utilise, statistique, p_value, difference_moyenne et normalite_diff.
  #' @examples
  #' d <- donnees_test_exemple()
  #' tester_apparies(d[["avant"]], d[["apres"]])
  #' @export
  tester_apparies <- function(x, y, alpha = 0.05) {
    if (!is.numeric(x) || !is.numeric(y) || length(x) != length(y)) {
      stop("'x' et 'y' doivent etre deux vecteurs numeriques de meme longueur.")
    }
    ok <- stats::complete.cases(x, y)
    x <- x[ok]; y <- y[ok]
    diffs <- y - x
    p_norm <- if (length(diffs) >= 3 && length(diffs) <= 5000 && stats::sd(diffs) > 0) {
      stats::shapiro.test(diffs)[["p.value"]]
    } else 0
    est_normal <- p_norm > alpha
    if (est_normal) {
      res <- stats::t.test(y, x, paired = TRUE)
      nom <- "Test t de Student apparie"
    } else {
      res <- stats::wilcox.test(y, x, paired = TRUE, exact = FALSE)
      nom <- "Test des rangs signes de Wilcoxon"
    }
    list(
      test_utilise = nom,
      statistique = round(unname(res[["statistic"]]), 4),
      p_value = round(res[["p.value"]], 4),
      difference_moyenne = round(mean(diffs), 3),
      normalite_diff = est_normal
    )
  }
