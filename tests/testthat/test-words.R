# cleanText() decides whether a token is a word before cleaning it. Up to 1.10.2
# it removed digits and punctuation from anything and kept what was left, so
# 19th became the word "th", U.S. became "us" and and/or became "andor".

none <- character(0)

test_that("a token with a number is not a word", {
  expect_identical(
    cleanText("In the 19th century, the 1990s, on the 2nd, le 1er, 17e, \u00e0s 10h30"),
    c("in", "the", "century", "the", "on", "the", "le", "\u00e0s")
  )
  expect_identical(cleanText("MP3 mp3 CO2 H2O L2 L2ers COVID19 B12 747SP 2017b 100ms 400Hz 5Km"), "covid")
  expect_identical(cleanText("l'11 dell'800 1,000,000 3.14 50% km\u00b2 x\u00b2 1.E.1 BA.5"), none)
  expect_identical(cleanText("n=10 p<0.05 3\u00d74 x+1"), none)
})

test_that("a note number is removed and its word stays", {
  expect_identical(
    cleanText("casa1 Garcia2, portugu\u00eas\u00b9 McGill3 fim.4 word[5] TITULO6 Garcia1,2 1Este"),
    c("casa", "garcia", "portugu\u00eas", "mcgill", "fim", "word", "titulo", "garcia", "este")
  )
  expect_identical(cleanText("l\u2019homme1", apostrophe = "keep"), "l'homme")
})

test_that("Roman ordinals are not words, and Roman numerals stay", {
  expect_identical(cleanText("le XIXe si\u00e8cle, Ier, XVIII\u00e8me, XXth, XX\u00ba"), c("le", "si\u00e8cle"))
  expect_identical(cleanText("Luis XIV vi di mix De Le Ce Vie"),
                   c("luis", "xiv", "vi", "di", "mix", "de", "le", "ce", "vie"))
})

test_that("money, degrees and ordinal signs are not words", {
  expect_identical(cleanText("US$5 R$ 20 \u20ac5 25 \u00b0C 77\u00b0F 20\u00baC"), none)
  expect_identical(cleanText("1\u00ba de maio, a 2\u00aa vez, 3.\u00ba e 4.\u00aa, n.\u00ba 5, D.\u00aa Maria"),
                   c("de", "maio", "a", "vez", "e", "maria"))
  expect_identical(cleanText("2\u00aa-feira"), "feira")
})

test_that("abbreviations with periods are not words", {
  expect_identical(cleanText("U.S. U.S (e.g., casa) i.e. 44 a.C. AA.VV. S.p.A. a.m./p.m. U.S.'s"), "casa")
  expect_identical(cleanText("J.A.Silva Ph.D. etc. Dr. fim."), c("silva", "phd", "etc", "dr", "fim"))
  expect_identical(cleanText("av. J.-C., \u00c9.-U. U.S.-based"), c("av", "based"))
})

test_that("one letter with a period is an abbreviation, unless it can end a sentence", {
  expect_identical(cleanText("M. Dantas, MM. (D. Maria), J. K. Rowling, p. 5, EE. UU., A. Silva"),
                   c("dantas", "maria", "rowling", "silva"))
  expect_identical(cleanText("Sim, \u00e9. You and I. S\u00e9culo XX. Pio II. vitamina C"),
                   c("sim", "\u00e9", "you", "and", "i", "s\u00e9culo", "xx", "pio", "ii", "vitamina", "c"))
})

test_that("web and e-mail addresses are not words", {
  expect_identical(
    cleanText("https://a.ca/b?c=d www.a.org (http://a.b) a.com, x@y.ca doi:10.1/x a.edu.br/x"), none
  )
  expect_identical(cleanText("[text](https://a.b)"), "text")
  # An @ for schwa is not an address.
  expect_identical(cleanText("[ka.r@k]"), "kark")
})

test_that("words written together are separated", {
  expect_identical(cleanText("and/or e/ou"), c("and", "or", "e", "ou"))
  expect_identical(cleanText("well--and affect\u2014and 1990\u20132000 north\u2013south"),
                   c("well", "and", "affect", "and", "north", "south"))
  expect_identical(cleanText("fim.Depois Nota:Este casa,mas foi...[que casa\u2026sol Paris(France) main_data"),
                   c("fim", "depois", "nota", "este", "casa", "mas", "foi", "que", "casa", "sol",
                     "paris", "france", "main", "data"))
  # A dash is never a hyphen, even when hyphens are kept.
  for (h in c("split", "join", "keep")) {
    expect_identical(cleanText("well--and affect\u2014and a \u2013 b", hyphen = h),
                     c("well", "and", "affect", "and", "a", "b"), info = h)
  }
})

test_that("brackets inside a word", {
  expect_identical(cleanText("menino(s) (re)fazer \u00e9tudiant(e)s professor(a)"),
                   c("meninos", "refazer", "\u00e9tudiantes", "professora"))
  expect_identical(cleanText("aluno(a) alunos(as) Prezado(a)s o(a)"), c("aluno", "alunos", "prezados", "o"))
})

test_that("transcriptions go through", {
  expect_identical(cleanText("ka.\u02c8za a.i ka:sa"), c("kaza", "ai", "kasa"))
  # Only some of the boundaries, or feet: the same shape as fim.depois.
  expect_identical(cleanText("supi.re \u0254r(ga.n\u00f8)(za.t\u0153r) (\u02c8ka.za)"),
                   c("supire", "\u0254rgan\u00f8zat\u0153r", "kaza"))
  for (lg in c("pt", "sp", "fr", "it", "en")) {
    x <- ipa(c("casa", "animal", "problema", "internet"), lg = lg)
    expect_identical(cleanText(x), gsub("[.\u02c8\u02cc]", "", x), info = lg)
  }
})

test_that("each side of a hyphen is cleaned by itself", {
  expect_identical(cleanText("COVID-19 19-year-old mid-1990s L1-L2"), c("covid", "year", "old", "mid"))
  expect_identical(cleanText("COVID-19 19-year-old bem-te-vi! L1-L2", hyphen = "keep"),
                   c("covid", "year-old", "bem-te-vi"))
  expect_identical(cleanText("COVID-19 19-year-old bem-te-vi! L1-L2", hyphen = "join"),
                   c("covid", "yearold", "bemtevi"))
})

test_that("clitics = TRUE works before punctuation and in capitals", {
  expect_identical(cleanText("Viu-o. Diz-me, DISSE-ME!", clitics = TRUE), c("viu", "diz", "disse"))
})

test_that("apostrophe = 'keep' accepts the usual stand-ins", {
  expect_identical(
    cleanText("l\u00b4homme l`homme l\u2018homme l\u2032homme l'\u00abhomme\u00bb l\u2019_homme_ dogs' '90s", apostrophe = "keep"),
    c(rep("l'homme", 6), "dogs")
  )
})

test_that("names and empty input", {
  expect_identical(cleanText(c(a = "casa sol", b = "19th", c = "mar")), c(a1 = "casa", a2 = "sol", c = "mar"))
  expect_identical(cleanText(c(a = "bem-te-vi 1", b = "19th"), hyphen = "keep"), c(a1 = "bem-te-vi"))
  for (h in c("split", "join", "keep")) {
    expect_identical(cleanText(none, hyphen = h), none)
    expect_identical(cleanText(c("19th", NA, ""), hyphen = h), none)
  }
})
