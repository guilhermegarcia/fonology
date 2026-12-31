#' Remove lookup/fallback metadata markers from phonemic strings
#'
#' @param x A character vector with phonemic strings
#' @return The same vector with non-segmental fallback markers removed
#' @noRd

.strip_fallback_markers <- function(x) {
  stringr::str_remove_all(x, "\\*")
}

#' Remove invisible characters and compose accents and ligatures
#'
#' Text copied from a PDF or a web page can carry characters nobody sees: soft
#' hyphens, zero-width spaces and joiners, direction marks, byte-order marks,
#' the variation selectors that follow an emoji.
#' It can also spell one letter as two code points (e + U+0301) or two letters
#' as one (the fi ligature, U+FB01). No lexicon key has any of these, so the
#' word would miss its entry and the fallback rules would transcribe the
#' leftovers.
#' @param x A character vector with orthographic text
#' @return The same vector (names included), in NFC and without those characters
#' @noRd
.clean_unicode <- function(x) {
  out <- as.character(x) |>
    stringr::str_remove_all(
      "[\u00ad\u200b-\u200f\u202a-\u202e\u2060-\u2064\u2066-\u206f\ufe00-\ufe0f\ufeff]"
    ) |>
    stringi::stri_replace_all_fixed(
      c("\ufb00", "\ufb01", "\ufb02", "\ufb03", "\ufb04", "\ufb05", "\ufb06"),
      c("ff", "fi", "fl", "ffi", "ffl", "st", "st"),
      vectorize_all = FALSE
    ) |>
    stringi::stri_trans_nfc()
  names(out) <- names(x)
  out
}

#' Tell words from what is left of punctuation, numbers and symbols
#'
#' Unicode also counts the stress marks and the ordinal signs (U+00BA, U+00AA)
#' as letters, so they are left out: neither makes a word by itself.
#' @param x A character vector, orthographic or phonemic
#' @return A logical vector, \code{NA} where \code{x} is \code{NA}
#' @noRd
.has_letter <- function(x) {
  stringr::str_detect(x, "(?![\u02c8\u02cc\u00ba\u00aa])\\p{L}")
}

#' Validate Portuguese broad transcriptions
#'
#' The Portuguese narrow pass introduces reduced vowels, affricates, regional
#' rhotics and other surface notation. Lookup and correction data must contain
#' none of those: they are broad inputs to narrow_pt_vec(), not pre-narrowed
#' outputs. This predicate is intentionally stricter than the general feature
#' inventory and also checks citation stress and syllable structure.
#' @param x Character vector of Portuguese IPA strings without fallback markers
#' @return A logical vector
#' @noRd
.is_pt_broad_ipa <- function(x) {
  x <- as.character(x)
  nfd <- stringi::stri_trans_nfd(x)

  inventory_chars <- .inventory("pt") |>
    paste0(collapse = "") |>
    stringr::str_split("", simplify = TRUE) |>
    as.character() |>
    unique()
  allowed_chars <- c(inventory_chars, ".", "\u02C8", "\u0303")

  chars_ok <- vapply(strsplit(nfd, ""), function(chars) {
    all(chars %in% allowed_chars)
  }, logical(1))

  one_stress <- stringr::str_count(nfd, stringr::fixed("\u02C8")) == 1L
  boundaries_ok <- !stringr::str_detect(nfd, "^\\.|\\.$|\\.{2,}")
  no_marker <- !stringr::str_detect(nfd, stringr::fixed("*"))
  # Surface-only symbols. The rhotic allophones are among them: broad
  # transcription writes the strong rhotic as /r/, and [x] is its narrow
  # realisation, alongside the other rhotic allophones listed here.
  no_surface <- !stringr::str_detect(
    nfd,
    paste0(
      "[\u0250\u0268\u026A\u028A\u0281\u027B\u0279\u014Bx",
      "\u02CC\u02D0\u02D1\u0361\u035C\\[\\]()]"
    )
  )

  syllables_ok <- vapply(stringr::str_split(nfd, stringr::fixed(".")), function(syls) {
    length(syls) > 0L && all(stringr::str_detect(
      syls,
      "[aeiou\u025B\u0254]"
    ))
  }, logical(1))

  !is.na(x) & nzchar(x) & chars_ok & one_stress & boundaries_ok &
    no_marker & no_surface & syllables_ok
}

#' Feature names available in allFeatures
#'
#' The 25 abbreviated feature names, in the column order used by
#' \code{allFeatures}.
#' @noRd

.feature_names <- c(
  "syl", "son", "cons", "cont", "DR", "lat", "nas", "strid", "vce",
  "sg", "cg", "ant", "cor", "distr", "lab", "hi", "lo", "back", "round",
  "vel", "tense", "long", "hitone", "hireg", "approx", "tap", "trill"
)

#' Language names accepted by getFeat() and getPhon()
#'
#' Maps every accepted spelling to a two-letter code.
#' @noRd

.available_lg <- c(
  portuguese = "pt", pt = "pt",
  spanish = "sp", sp = "sp",
  french = "fr", fr = "fr",
  italian = "it", it = "it",
  english = "en", en = "en"
)

#' Phonemic inventory for a language
#'
#' Single source of truth for the segments belonging to a language. The
#' inventories live in the \code{vowels_XX}/\code{consonants_XX} datasets, so
#' the feature functions and the documented datasets can never disagree.
#' @param lg A two-letter code, or any spelling accepted by \code{.available_lg}
#' @return A character vector of IPA segments
#' @noRd

.inventory <- function(lg) {
  code <- .available_lg[[stringr::str_to_lower(lg)]]
  c(
    .get_pkg_data(paste0("vowels_", code)),
    .get_pkg_data(paste0("consonants_", code))
  )
}

#' Resolve the lg argument of getFeat()/getPhon()
#'
#' A length-one \code{lg} names a language; anything longer is a user-supplied
#' inventory.
#' @param lg A language name or a vector of IPA segments
#' @return A character vector of IPA segments
#' @noRd

.resolve_lg <- function(lg, call = rlang::caller_env()) {
  lg <- as.character(lg)

  if (length(lg) == 1) {
    if (is.na(lg) || !stringr::str_to_lower(lg) %in% names(.available_lg)) {
      cli::cli_abort(
        c(
          "Language not supported (or misspelled): {.val {lg}}.",
          "i" = "Available: {.val {names(.available_lg)}}.",
          "i" = "To use your own inventory, pass a vector instead, e.g. {.code lg = c(\"a\", \"i\", \"u\", \"p\", \"b\")}."
        ),
        call = call
      )
    }

    return(.inventory(lg))
  }

  lg
}

#' Alias map for IPA spellings that allFeatures does not use
#'
#' Names are alternative spellings, values are the spelling stored in
#' \code{allFeatures}. Single-codepoint aliases are substituted anywhere in a
#' string; the affricate aliases are ambiguous as substrings (a plain sequence
#' of /t/ and /s/ is not an affricate), so they only apply to a whole segment.
#' @noRd

.ipa_aliases_any <- c(
  "\u0261" = "g", # script g -> ASCII g
  "\u025a" = "\u0259\u02de", # r-coloured schwa
  "\u025d" = "\u025c\u02de" # r-coloured open-mid central vowel
)

.ipa_aliases_exact <- c(
  "t\u0283" = "t\u0361\u0283",
  "d\u0292" = "d\u0361\u0292",
  "ts" = "t\u0361s",
  "dz" = "d\u0361z"
)

#' Normalise IPA symbols for lookup in allFeatures
#'
#' Applies NFD normalisation (allFeatures stores decomposed forms, so
#' precomposed input such as a precomposed a-tilde would not match otherwise)
#' plus the alias map above.
#' @param x A character vector of IPA segments
#' @return The same vector in the spelling used by \code{allFeatures}
#' @noRd

.norm_ipa <- function(x) {
  x <- stringi::stri_trans_nfd(as.character(x))

  for (from in names(.ipa_aliases_any)) {
    x <- stringr::str_replace_all(x, stringr::fixed(from), .ipa_aliases_any[[from]])
  }

  hit <- match(x, names(.ipa_aliases_exact))
  x[!is.na(hit)] <- unname(.ipa_aliases_exact)[hit[!is.na(hit)]]

  x
}

#' Feature table restricted to an inventory
#'
#' Looks every segment up in \code{allFeatures} and errors, naming the culprits,
#' if any is absent - segments must never be dropped silently, since a dropped
#' segment yields a wrong (but plausible) feature matrix.
#' @param inv A character vector of IPA segments
#' @return A tibble with one row per segment. The \code{ipa} column holds the
#' caller's own spelling, so results are returned in the notation that was
#' provided.
#' @noRd

.feature_table <- function(inv, call = rlang::caller_env()) {
  inv <- as.character(inv)
  all_features <- .get_pkg_data("allFeatures")

  if (length(inv) == 0) {
    cli::cli_abort("Empty phonemic inventory.", call = call)
  }

  inv <- unique(inv[!is.na(inv)])
  rows <- match(.norm_ipa(inv), all_features$ipa)

  if (anyNA(rows)) {
    missing_seg <- inv[is.na(rows)]

    cli::cli_abort(
      c(
        "{length(missing_seg)} segment{?s} absent from allFeatures: {.val {missing_seg}}.",
        "i" = "Check the transcription, or see {.code data(allFeatures)} for the symbols available."
      ),
      call = call
    )
  }

  out <- all_features[rows, , drop = FALSE]
  out$ipa <- inv

  out
}

#' Word generator for Portuguese
#'
#' Returns IPA phonemic transcription for a nonce word given a specific weight profile.
#' @param profile The weight profile of the desired string using Ls or Hs
#' @param palatalization Whether t and d should palatalize before i (defaults to \code{FALSE})
#' @noRd
#' @return The IPA transcription of said string

gen_pt <- function(profile = "LLL", palatalization = F) {
  vowels <- "a.e.i.o.u" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  semivowels <- "j.w" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  liquids <- "l.\u0280.r.\u028e" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  nasals <- "m.n.\u0272" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  fricatives <- "f.v.s.z.\u0283.\u0292.\u0280" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  plosives <- "p.b.t.d.k.g" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()


  # Desired profile:
  weight <- profile # For stress candidates later on
  profile <- profile |>
    stringr::str_split("") |>
    unlist()

  # Phonotactics:
  nucleus <- vowels
  onsets <- "p.b.t.d.k.g.f.v.s.z.\u0283.\u0292.\u0280.m.n.l.\u0280" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()
  codas <- "s.l.r.m.n" |>
    stringr::str_split(pattern = "\\.") |>
    unlist()

  clusters <- "pr.br.tr.dr.kr.gr.pl.bl.kl.gl"

  # Syllables:
  syllables <- c()


  # Create syllables and avoid two identical onsets in sequence (OCP):
  for (s in 1:length(profile)) {
    if (profile[s] == "L") {
      # create light syllable

      if (s == 1) {
        syllables[length(syllables) + 1] <- stringr::str_c(sample(onsets, size = 1),
          sample(nucleus, size = 1),
          collapse = ""
        )
      } else {
        candidate <- stringr::str_c(sample(onsets, size = 1),
          sample(nucleus, size = 1),
          collapse = ""
        )
        previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
        currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")

        while (previousOnset == currentOnset) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        while (previousOnset %in% c("s", "z", "\u0283", "\u0292") & currentOnset %in% c("s", "z", "\u0283", "\u0292")) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        while (previousOnset %in% c("m", "n") & currentOnset %in% c("m", "n")) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        syllables[length(syllables) + 1] <- candidate
      }
    } else if (profile[s] == "H") {
      # create heavy syllable

      if (s == 1) {
        syllables[length(syllables) + 1] <- stringr::str_c(sample(onsets, size = 1),
          sample(nucleus, size = 1),
          sample(codas, size = 1),
          collapse = ""
        )
      } else {
        candidate <- stringr::str_c(sample(onsets, size = 1),
          sample(nucleus, size = 1),
          sample(codas, size = 1),
          collapse = ""
        )
        previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
        currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")

        while (previousOnset == currentOnset) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            sample(codas, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        while (previousOnset %in% c("s", "z", "\u0283", "\u0292") & currentOnset %in% c("s", "z", "\u0283", "\u0292")) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            sample(codas, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        while (previousOnset %in% c("m", "n") & currentOnset %in% c("m", "n")) {
          candidate <- stringr::str_c(sample(onsets, size = 1),
            sample(nucleus, size = 1),
            sample(codas, size = 1),
            collapse = ""
          )
          previousOnset <- stringr::str_extract(string = syllables[length(syllables)], pattern = "^\\w{1}")
          currentOnset <- stringr::str_extract(string = candidate, pattern = "^\\w{1}")
        }

        syllables[length(syllables) + 1] <- candidate
      }
    }
  }



  # Replace i/u final with e/o:

  if (stringr::str_detect(
    string = syllables[length(syllables)],
    pattern = "[iu]\\w*$"
  )) {
    syllables[length(syllables)] <- stringr::str_replace(
      string = syllables[length(syllables)],
      pattern = "u$",
      replacement = "o"
    )
    syllables[length(syllables)] <- stringr::str_replace(
      string = syllables[length(syllables)],
      pattern = "i$",
      replacement = "e"
    )
  }

  # Now add clusters and low-mid vowels:

  # Clusters: at most 1/word
  nSyl <- syllables |> length()

  # Create a version where all candidates have complex onsets:
  clusterSyl <- syllables |>
    stringr::str_replace(
      pattern = "([pbtdkgfv])([aeiou])",
      replacement = "\\1r\\2"
    )

  randomOrder <- sample(x = seq(1, nSyl), size = nSyl, replace = F)

  # Now loop through syllables to add one cluster:
  for (i in randomOrder) {
    if (stringr::str_detect(
      string = syllables[i],
      pattern = "([pbtdkgfv])([aeiou])"
    )) {
      syllables[i] <- clusterSyl[i]
      break
    }
  }

  # Now we have (at most) on syllable with a complex onset in "syllables"
  word <- syllables |>
    stringr::str_c(collapse = "")

  # double_C = function(s = ""){
  #
  #   doubleCs = "p{2,}|b{2,}|c{2,}|t{2,}|d{2,}|k{2,}|g{2,}|l{2,}|m{2,}|n{2,}|f{2,}|v{2,}"
  #
  #   single_C = stringr::str_extract(s,
  #                          pattern = doubleCs) |>
  #     stringr::str_sub(start = 1, end = 1)
  #
  #   empty_s = stringr::str_replace_all(s,
  #                             pattern = doubleCs,
  #                             replacement = "#")
  #
  #   final_s = empty_s |>
  #     stringr::str_replace_all(pattern = "#",
  #                     replacement = single_C)
  #
  #   return(final_s)
  #
  #
  # }


  # assign stress probabilistically:
  word <- word |>
    # double_C() |>
    syllabify_pt()

  if (weight %in% c("HLL", "LLL")) {
    word <- word |>
      apu_candidates() |>
      dact_pt()
  } else if (weight %in% c("LLH", "LH", "HH", "LHH")) {
    word <- word |>
      pu_candidates() |>
      spond_pt()
  } else {
    word <- word |>
      stress_pt()
  }


  # Now add low-mid if the syllable is stressed /e o/
  toLower <- sample(x = c(0, 1), size = 1, prob = c(0.6, 0.4))

  if (toLower == 1) {
    word <- stringr::str_replace(word,
      pattern = "(\u02c8\\w{1,2})[e]",
      replacement = "\\1\u025b"
    )

    word <- stringr::str_replace(word,
      pattern = "(\u02c8\\w{1,2})[o]",
      replacement = "\\1\u0254"
    )
  }

  # Final corrections given phonotactic rules in Portuguese:

  if (palatalization == T) {
    word <- stringr::str_replace_all(word,
      pattern = "t([i])",
      replacement = "t\u0361\u0283\\1"
    )

    word <- stringr::str_replace_all(word,
      pattern = "d([i])",
      replacement = "d\u0361\u0292\\1"
    )
  }

  # rC onsets must resyllabify
  word <- stringr::str_replace_all(word,
    pattern = "([aeiou])\\.r(?!([aeiou]))",
    replacement = "\\1r.\\2"
  )

  word <- stringr::str_replace_all(word,
    pattern = "l($|\\.)",
    replacement = "w\\1"
  )

  word <- stringr::str_replace_all(word,
    pattern = "n$",
    replacement = "m"
  )

  word <- stringr::str_replace_all(word,
    pattern = "s\\.\u02c8?[\u0292\u0283]",
    replacement = "s.t"
  )

  word <- stringr::str_replace_all(word,
    pattern = "\u0254([mn])",
    replacement = "o\\1"
  )

  word <- stringr::str_replace_all(word,
    pattern = "\u025b([mn])",
    replacement = "e\\1"
  )

  word <- stringr::str_replace_all(word,
    pattern = "m\\.(\u02c8?[fvsztdkg\u0292\u0283x\u0280])",
    replacement = "n.\\1"
  )

  word <- stringr::str_replace_all(word,
    pattern = "n\\.(\u02c8?[pb])",
    replacement = "m.\\1"
  )

  word <- stringr::str_replace_all(word,
    pattern = "uw",
    replacement = "ow"
  )



  # OCP for vowels:
  word <- stringr::str_replace(
    string = word,
    pattern = "(\\w+a\\w*\\.\\w+)a(\\w*\\.\\w+a\\w*)",
    replacement = "\\1i\\2"
  )

  word <- stringr::str_replace(
    string = word,
    pattern = "(\\w+e\\w*\\.\\w+)e(\\w*\\.\\w+e\\w*)",
    replacement = "\\1u\\2"
  )

  word <- stringr::str_replace(
    string = word,
    pattern = "(\\w+o\\w*\\.\\w+)o(\\w*\\.\\w+o\\w*)",
    replacement = "\\1a\\2"
  )

  word <- stringr::str_replace(
    string = word,
    pattern = "(\\w+i\\w*\\.\\w+)i(\\w*\\.\\w+i\\w*)",
    replacement = "\\1e\\2"
  )

  word <- stringr::str_replace(
    string = word,
    pattern = "(\\w+u\\w*\\.\\w+)u(\\w*\\.\\w+u\\w*)",
    replacement = "\\1o\\2"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(s\\.\u02c8?)s",
    replacement = "\\1t"
  )


  # OCP for coda-onsets:
  # "s.l.r.m.n"

  word <- stringr::str_replace_all(word,
    pattern = "(n\\.\u02c8?)m",
    replacement = "\\1t"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(m\\.\u02c8?)n",
    replacement = "\\1p"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(n\\.\u02c8?)n",
    replacement = "\\1d"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(m\\.\u02c8?)m",
    replacement = "\\1p"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(s\\.\u02c8?)s",
    replacement = "\\1t"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(l\\.\u02c8?)l",
    replacement = "\\1t"
  )

  word <- stringr::str_replace_all(word,
    pattern = "(r\\.\u02c8?)r",
    replacement = "\\1d"
  )

  # The strong rhotic was built with the U+0280 placeholder and the tap as r;
  # write both as phonemes.
  word <- phonemic_rhotics_pt(word)

  return(word)
}

#' Bigram probability for Portuguese - helper function
#'
#' Given a phonemically transcribed string, the function returns its bigram probability in log using the lexicon in the Portuguese Stress Lexicon as reference
#'
#' @param word A possible string in Portuguese in its phonemic form without syllabification or stress. The only diacritic that should be used is a tilde for nasals.
#' @return The phonemic transcription for the string in question
#' @noRd

biGram_pt_helper <- function(word = "") {
  bigrams <- .get_pkg_data("bigrams_pt")

  if (sum(stringr::str_detect(string = word, pattern = "[chqy]")) > 0) {
    cli::cli_alert_danger("Input must be phonemic, not orthographic.")
    return(NA)
  }
  word <- word |>
    stringr::str_remove_all("\\.|\u02c8")

  word <- stringr::str_c("^", word, "$") |>
    stringr::str_split("") |>
    unlist() |>
    stringr::str_c(collapse = " ")

  bigramProb <- ngram::ngram(str = word, n = 2) |>
    ngram::get.phrasetable() |>
    tibble::as_tibble(.name_repair = "minimal") |>
    tidyr::uncount(freq) |>
    dplyr::mutate(ngrams = str_remove_all(ngrams, pattern = "\\s")) |>
    dplyr::select(-c(prop)) |>
    dplyr::left_join(bigrams, by = "ngrams") |>
    dplyr::filter(!ngrams %in% c("^^", "$$", "^$", "$^"))

  bigramProb[is.na(bigramProb$prop), ]$prop <- 1e-10

  bigramProb <- bigramProb |>
    dplyr::summarize(prob = log(prod(prop))) |>
    dplyr::pull(prob)

  return(bigramProb)
}
