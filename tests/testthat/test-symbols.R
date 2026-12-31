# cleanText() returns words, and ipa() is NA when there is nothing to
# transcribe. Before 1.10.2 a lone asterisk or symbol came through as a word,
# and ipa() wrote it as a bare stress mark.

test_that("tokens without a letter are dropped", {
  expect_identical(cleanText("o fim. * * * Cap\u00edtulo dois"), c("o", "fim", "cap\u00edtulo", "dois"))
  expect_identical(cleanText(c("*", "**", "***")), character(0))
  expect_identical(cleanText("\u20ac 5 + 3 = 8 | \u2192 \u25aa \u00bd \u2167 \uf0b7 \u00a9"), character(0))
  expect_identical(cleanText("a - b \u2014 c", hyphen = "keep"), c("a", "b", "c"))
})

test_that("symbols and superscript numbers next to a word are removed", {
  expect_identical(cleanText("casa\u00b9 palavra\u00b2\u00b3 fim\u2074"), c("casa", "palavra", "fim"))
  expect_identical(cleanText("Google\u2122 R$20 C++ m^r"), c("google", "r", "c", "mr"))
  expect_identical(cleanText("x\u00b2 + y\u00b3"), c("x", "y"))
  # Red heart: the symbol is followed by an invisible variation selector.
  expect_identical(cleanText("casa\u2764\ufe0f \U0001F600"), "casa")
  expect_identical(ipa(cleanText("casa\u00b9 casa\u2764\ufe0f"), lg = "pt"), rep("\u02c8ka.za", 2))
})

test_that("the ordinal sign goes with its number, and stays in an abbreviation", {
  expect_identical(cleanText("1\u00ba de maio, a 2\u00aa vez, 3.\u00ba e 4.\u00aa, \u00ba"),
                   c("de", "maio", "a", "vez", "e"))
  expect_identical(cleanText("n\u00ba 5, D.\u00aa Maria"), c("n\u00ba", "d\u00aa", "maria"))
})

test_that("fallback markers, IPA symbols and the metre symbols stay", {
  expect_identical(cleanText(c("casa*", "*casa")), c("casa*", "*casa"))
  expect_identical(cleanText("\u0259\u02de ma\u02e5 k\u02b0a\u02d0"), c("\u0259\u02de", "ma\u02e5", "k\u02b0a\u02d0"))
  expect_identical(cleanText("20 m\u00b2, 30m\u00b3 e 5 km\u00b2"), c("m\u00b2", "m\u00b3", "e", "km"))
  expect_identical(ipa(cleanText("20 m\u00b2"), lg = "fr"), "m\u025b.t\u0281\u00f8.ka.\u0281e")
})

test_that("ipa() is NA when there is nothing to transcribe", {
  nothing <- c("*", "***", "...", "-", "\u20ac", "\u00bd", "\u00ba", "\u02c8")
  for (lg in c("pt", "sp", "fr", "it", "en")) {
    expect_identical(ipa(nothing, lg = lg), rep(NA_character_, length(nothing)), info = lg)
  }
  expect_identical(ipa(c("h", "casa"), lg = "pt"), c(NA, "\u02c8ka.za"))
  expect_identical(ipa(c("h", "casa"), lg = "sp"), c(NA, "\u02c8ka.sa"))
  expect_identical(ipa("*", lg = "pt", narrow = TRUE), NA_character_)
  # Letters with a name in the lexicon are still transcribed.
  expect_identical(ipa("h", lg = "en"), "\u02c8e\u026at\u0283")
  expect_identical(ipa(c("", " "), lg = "pt"), c("", ""))
})
