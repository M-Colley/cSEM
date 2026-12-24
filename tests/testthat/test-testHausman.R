test_that("testHausman() works if only some equations have instruments", {
  res <- csem(satisfaction,
              "EXPE ~ IMAG
               QUAL ~ EXPE
               SAT  ~ IMAG + QUAL
               IMAG <~ imag1 + imag2 + imag3
               EXPE <~ expe1 + expe2 + expe3
               QUAL <~ qual1 + qual2 + qual3
               SAT  <~ sat1 + sat2 + sat3",
              .approach_paths = "2SLS",
              .instruments = list(SAT = c("IMAG", "EXPE")))
  out <- testHausman(res, .R = 10, .seed = 1)
  
  # Control function regression on the construct scores as reference
  scores <- as.data.frame(res$Estimates$Construct_scores)
  scores$Resid_QUAL <- stats::resid(stats::lm(QUAL ~ IMAG + EXPE, data = scores))
  ref <- stats::coef(stats::lm(SAT ~ IMAG + QUAL + Resid_QUAL, data = scores))[-1]
  
  expect_named(out$Regressions, "SAT")
  expect_equal(out$Regressions$SAT$Name, names(ref))
  expect_equal(out$Regressions$SAT$Estimate, unname(ref))
})
