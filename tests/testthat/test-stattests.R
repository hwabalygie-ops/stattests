test_that("Les fonctions principales de stattests fonctionnent sans erreur", {
  d <- donnees_test_exemple(n = 60, graine = 42)
  expect_equal(nrow(d), 60)

  choix <- choisir_test("continue", "categorielle", nb_groupes = 3, normal = FALSE)
  expect_match(choix[["test_recommande"]], "Kruskal")

  app <- tester_apparies(d[["avant"]], d[["apres"]])
  expect_true(app[["p_value"]] < 0.05)

  aov_res <- tester_anova_multi(d, "apres", "groupe", "sexe")
  expect_true(nrow(aov_res) >= 3)

  reg <- tester_cor_reg(d, "apres", "predicteur", type = "lineaire")
  expect_true(reg[["r2"]] > 0.5)

  ph <- analyse_posthoc_effet(d, "apres", "groupe", parametrique = TRUE)
  expect_equal(nrow(ph[["comparaisons"]]), 3)

  pw <- calculer_puissance("t.test", taille_effet = 0.5, puissance = 0.80)
  expect_equal(ceiling(pw[["n"]]), 64)
})
