# syllable() and precomposed nasal vowels.

test_that("precomposed nasal vowels are nuclei, like the decomposed ones", {
  # i, e, u, y with a tilde exist as one code point (U+0129, U+1EBD, U+0169, U+1EF9)
  # and as vowel + U+0303. ipa() writes the second form, but typed or pasted IPA
  # often has the first; syllable() used to treat it as a consonant, returning the
  # whole syllable as onset and as coda and NA as nucleus.
  composed_of <- c(i = "ĩ", e = "ẽ", u = "ũ", y = "ỹ")
  for (v in names(composed_of)) {
    for (s in c(composed_of[[v]], stringr::str_c(v, "̃"))) {
      syl <- stringr::str_c("ʃ", s)
      expect_equal(syllable(syl, const = "onset"), "ʃ")
      expect_equal(syllable(syl, const = "nucleus"), s)
      expect_true(is.na(syllable(syl, const = "coda")))
    }
  }
  # In a closed syllable and with an off-glide.
  expect_equal(syllable("mũs", const = "nucleus"), "ũ")
  expect_equal(syllable("mũs", const = "coda"), "s")
  expect_equal(syllable("ʃĩw", const = "nucleus"), "ĩw")
})

test_that("a and o with a tilde still work, precomposed or not", {
  expect_equal(syllable("mã", const = "nucleus"), "ã")
  expect_equal(syllable("mã", const = "nucleus"), "ã")
  expect_equal(syllable("põs", const = "coda"), "s")
})
