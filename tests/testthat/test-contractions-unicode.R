# Contractions keep their own lexicon entry, and characters that text copied
# from a PDF or a web page brings along do not break the lookup.

test_that("English contractions are not read as the word left without the apostrophe", {
  expect_equal(
    ipa(c("we'll", "she'll", "i'll", "we're", "i'd", "she'd", "i'm", "ma'am"), lg = "en"),
    c("\u02c8wil", "\u02c8\u0283il", "\u02c8a\u026al", "\u02c8wi\u0279",
      "\u02c8a\u026ad", "\u02c8\u0283id", "\u02c8a\u026am", "\u02c8m\u00e6m")
  )
  expect_equal(
    ipa(c("well", "shell", "ill", "were", "shed"), lg = "en"),
    c("\u02c8w\u025bl", "\u02c8\u0283\u025bl", "\u02c8\u026al", "\u02c8w\u025d", "\u02c8\u0283\u025bd")
  )
})

test_that("curly apostrophes and capitals find the same entry", {
  expect_equal(ipa("We\u2019ll", lg = "en"), ipa("we'll", lg = "en"))
})

test_that("an unlisted apostrophe form still falls back to the stripped word", {
  expect_equal(ipa("zzyx's", lg = "en"), ipa("zzyxs", lg = "en"))
})

test_that("a user entry with an apostrophe overrides the lexicon", {
  old <- Fonology:::.get_user_lex("en_ipa_lex")
  on.exit(Fonology:::.set_user_lex("en_ipa_lex", old))
  Fonology:::.set_user_lex("en_ipa_lex", c(old, "we'll" = "TEST"))
  expect_equal(ipa(c("we'll", "well"), lg = "en"), c("TEST", "\u02c8w\u025bl"))
})

test_that("cleanText() then ipa() handles running English text", {
  tokens <- cleanText("\u201cWe\u2019ll see,\u201d she said; I'm 'sure'.", apostrophe = "keep")
  expect_equal(tokens, c("we'll", "see", "she", "said", "i'm", "sure"))
  expect_equal(ipa(tokens[c(1, 5)], lg = "en"), c("\u02c8wil", "\u02c8a\u026am"))
})

test_that("decomposed accents match the lexicon", {
  nfd <- stringi::stri_trans_nfd(c("cora\u00e7\u00e3o", "caf\u00e9"))
  expect_false(identical(nfd, c("cora\u00e7\u00e3o", "caf\u00e9")))
  expect_identical(ipa(nfd, lg = "pt"), ipa(c("cora\u00e7\u00e3o", "caf\u00e9"), lg = "pt"))
  expect_identical(cleanText(nfd), c("cora\u00e7\u00e3o", "caf\u00e9"))
})

test_that("invisible characters and ligatures do not reach the transcription", {
  dirty <- c("co\u00adra\u00e7\u00e3o", "\ufeffcasa", "ca\u200bsa", "ca\u200dsa", "o\ufb01cial", "\ufb02or")
  clean <- c("cora\u00e7\u00e3o", "casa", "casa", "casa", "oficial", "flor")
  expect_identical(cleanText(dirty), clean)
  expect_identical(ipa(dirty, lg = "pt"), ipa(clean, lg = "pt"))
})

test_that("names, missing and empty input behave as before", {
  expect_identical(cleanText(c(a = "casa sol")), c(a1 = "casa", a2 = "sol"))
  expect_identical(ipa(c(NA, "", "casa"), lg = "pt"), c(NA, "", "\u02c8ka.za"))
  expect_identical(ipa(c(NA, "", "it's"), lg = "en"), c(NA, "", "\u02c8\u026ats"))
})
