#' Text cleaner
#'
#' Given a string or a vector of strings, the function splits it into words,
#' drops what is not a word (numbers, web addresses, abbreviations) and strips
#' punctuation, symbols, stress marks and case.
#'
#' The return value is a vector of tokens, so it is generally \emph{not} the
#' same length as the input: a hyphenated form may yield two tokens and an
#' element without letters yields none. Do not call this function
#' inside \code{dplyr::mutate()} on a word-list column, where a changed length
#' is silently recycled against the other columns.
#'
#' @section What is not a word:
#' These tokens are dropped whole. Removing only their digits or periods would
#' leave another word behind (\emph{th}, \emph{co}, \emph{us}), which
#' \code{ipa()} would transcribe.
#'
#' \itemize{
#'   \item Anything with a number: \code{19th}, \code{1er}, \code{1990s},
#'     \code{10h30}, \code{MP3}, \code{CO2}, \code{L2}, \code{n=10}. The
#'     exception is a note number next to a word (\code{casa1}, or with a
#'     superscript 1), where only the number is removed.
#'   \item Roman ordinals: \code{XIXe}, \code{Ier}. Other Roman numerals stay,
#'     because many are also words (\emph{vi}, \emph{di}, \emph{mix}) and the
#'     English lexicon has \emph{II}, \emph{III} and \emph{IV}.
#'   \item Amounts of money (\code{US$5}, \code{R$}) and the letter after a
#'     degree sign (C for Celsius).
#'   \item Web and e-mail addresses.
#'   \item Abbreviations with periods or an ordinal sign: \code{U.S.},
#'     \code{e.g.}, \code{a.C.}, and one letter with a period: \code{M.},
#'     \code{p.} Longer ones look like the last word of a sentence and stay:
#'     \code{etc.}, \code{Dr.}
#'   \item Whatever has no letter: a scene break (\code{* * *}), a bullet.
#' }
#'
#' Some symbols stay: an asterisk next to a word, because it marks a fallback
#' transcription; the symbols of the IPA, such as the rhotic hook and the tone
#' letters; and three that the French lexicon can read, those for square metre,
#' cubic metre and number (an \emph{n} with a degree sign).
#'
#' @section Words written together:
#' A slash, a long dash, or punctuation with no space after it separates words:
#' \code{and/or}, \code{well--and} and \code{fim.Depois} are two tokens each. A
#' single period or colon only does so before a capitalized word, because it is
#' also a syllable boundary (\code{ka.za}) and a length mark. Brackets inside a
#' word are removed (\code{menino(s)}), except around a gender ending:
#' \code{aluno(a)} is \code{"aluno"}.
#'
#' @section Hyphens:
#' Hyphenated words in Portuguese fall into classes that call for different
#' treatment, and the function cannot reliably tell a derivational prefix
#' (\code{anti-aborto}) from a lexicalised compound (\code{guarda-chuva}), so
#' the choice is the caller's:
#'
#' \itemize{
#'   \item \code{"split"} (default) treats a hyphen as a token boundary, so
#'     \code{"guarda-chuva"} yields two tokens. This keeps the output inside
#'     the lexicon: \code{guarda} and \code{chuva} both have dictionary
#'     transcriptions.
#'   \item \code{"join"} removes the hyphen and returns one token,
#'     \code{"guardachuva"}. Useful when the prosodic word is the unit of
#'     interest, but be aware that joined forms are usually out of vocabulary,
#'     so \code{ipa()} falls back to its heuristic and marks the result.
#'   \item \code{"keep"} leaves the hyphen in place, so the caller can decide
#'     downstream.
#' }
#'
#' @section Apostrophes:
#' French and Italian elide function words before a vowel (\emph{l'homme},
#' \emph{dell'acqua}), and English contracts them (\emph{we'll}). \code{"remove"}
#' (default) deletes the apostrophe, which turns those forms into
#' out-of-vocabulary strings such as \code{"lhomme"}, or into other words, such
#' as \code{"well"}. \code{"keep"} preserves a word-internal apostrophe,
#' normalized to the straight form, so that \code{ipa()} can find the
#' contraction, or transcribe the clitic and its host separately. Use it for
#' English, French and Italian text.
#'
#' @section Invisible characters:
#' Soft hyphens, zero-width characters and byte-order marks are removed,
#' ligatures (\emph{fi} or \emph{fl} as a single character) are split, and
#' accents typed as separate combining marks are composed, so that text copied
#' from a PDF or a web page matches the lexicons.
#'
#' @param text A string, or a vector of strings already split into words
#' @param hyphen How to treat hyphens: \code{"split"} (default), \code{"join"}
#'   or \code{"keep"}. See the Hyphens section.
#' @param clitics If \code{TRUE}, remove a hyphenated Portuguese enclitic
#'   before hyphens are handled, so \code{"diz-me"} yields \code{"diz"}
#'   instead of two tokens. Portuguese-specific, and \code{FALSE} by default:
#'   dropping the clitic removes a syllable from the prosodic word, which is
#'   not always what you want.
#' @param apostrophe How to treat word-internal apostrophes: \code{"remove"}
#'   (default) or \code{"keep"}. See the Apostrophes section.
#' @return A character vector of cleaned tokens, with no \code{NA} and no
#'   element without a letter
#' @examples
#' cleanText(text = "Este \u00e9 um texto em portugu\u00eas? This is a text in English!")
#' cleanText(text = "guarda-chuva")
#' cleanText(text = "guarda-chuva", hyphen = "join")
#' cleanText(text = "diz-me", clitics = TRUE)
#' cleanText(text = "l'homme", apostrophe = "keep")
#' cleanText(text = "We'll see", apostrophe = "keep")
#' cleanText(text = "In the 19th century, and/or later (e.g. the 1990s).")
#' @export

cleanText <- function(text = "", hyphen = c("split", "join", "keep"),
                      clitics = FALSE, apostrophe = c("remove", "keep")) {
  hyphen <- match.arg(hyphen)
  apostrophe <- match.arg(apostrophe)

  # Tokenize on whitespace first: an address, an abbreviation or an amount can
  # only be recognized whole.
  tokens <- .clean_unicode(text) |>
    .split_tokens("\\s+") |>
    .drop_addresses() |>
    .drop_abbreviations() |>
    .split_glued()

  # Clitic removal, if requested, needs one word at a time, in lower case and
  # without the punctuation that follows, because its pattern is anchored to the
  # end of the string.
  if (isTRUE(clitics)) {
    host <- tokens |>
      stringr::str_remove("[^\\p{L}\\p{M}\\p{N}*]+$") |>
      stringr::str_to_lower()
    stripped <- strip_clitic_pt(host)
    found <- which(stripped != host)
    tokens[found] <- stripped[found]
  }

  # Each side of a hyphen is cleaned by itself, so that COVID-19 loses the 19 and
  # not the word, whatever happens to the hyphen afterwards.
  parts <- stringr::str_split(tokens, "[-\u2010\u2011]")
  token <- rep(seq_along(parts), lengths(parts))
  output <- unlist(parts)
  if (is.null(output)) {
    return(character(0))
  }

  output <- output |>
    stringr::str_remove_all("[\u02c8\u02cc]") |>
    .drop_amounts() |>
    .strip_punctuation() |>
    .drop_numbers()

  if (apostrophe == "remove") {
    output <- stringr::str_remove_all(output, "'")
  }

  output <- stringr::str_to_lower(output)

  # A single policy for degenerate tokens, applied at every input length: an
  # element with no letter left is dropped rather than kept as NA. The
  # previous version dropped them for length-1 input and returned NA for
  # longer input, which meant nGramTbl() could receive the literal string "NA".
  word <- !is.na(output) & .has_letter(output)
  output <- output[word]
  token <- token[word]

  if (hyphen == "split") {
    return(output)
  }

  joined <- vapply(
    split(unname(output), token), paste, character(1),
    collapse = if (hyphen == "keep") "-" else "", USE.NAMES = FALSE
  )
  names(joined) <- names(tokens)[unique(token)]
  joined
}

# ---- Steps of cleanText() ---------------------------------------------------
# All vectorized; NA in, NA out. text2IPA ports them to JavaScript, so the
# patterns only use what ICU and JavaScript have in common.

.split_tokens <- function(x, pattern) {
  out <- unlist(stringr::str_split(x, pattern))
  if (is.null(out)) character(0) else out
}

# Web and e-mail addresses. Without http or www, only the endings that cannot
# be a syllable: treccani.it and speedtest.net look like ka.za.
.drop_addresses <- function(x) {
  x <- stringr::str_remove(
    x, "(?<![\\p{L}\\p{N}])(?:[Hh][Tt][Tt][Pp][Ss]?://|[Ww][Ww][Ww]\\.|[Dd][Oo][Ii]:)\\S*"
  )
  address <- "[\\p{L}\\p{N}]@[\\p{L}\\p{N}-]+\\.\\p{L}|[\\p{L}\\p{N}]\\.(?:com|org|edu|gov)(?:\\.\\p{L}{2})?(?:/|[^\\p{L}\\p{N}]*$)"
  x[which(stringr::str_detect(x, address))] <- ""
  x
}

# U.S., e.g., a.C., AA.VV., J.-C. Without the last period (U.S), a capital is
# needed: a.i could be two syllables. One letter with a period is an initial or an
# abbreviation too (M., p.), except the vowels that can end a sentence, and so is a
# doubled capital (EE. UU., MM.), except in a Roman numeral (II, XX, CC).
.drop_abbreviations <- function(x) {
  x <- x |>
    stringr::str_remove_all(
      "(?<![\\p{L}\\p{M}\\p{N}.])(?:(?:\\p{L}|\\p{Lu}{2})\\.-?){2,}(?:['\u2019]s)?(?![\\p{L}\\p{M}\\p{N}])"
    ) |>
    stringr::str_remove_all(
      "(?<![\\p{L}\\p{M}\\p{N}.])(?=\\p{Ll}?\\.?\\p{Lu})(?:(?:\\p{L}|\\p{Lu}{2})\\.)+(?:\\p{L}|\\p{Lu}{2})(?![\\p{L}\\p{M}\\p{N}])"
    )
  single <- "^\\P{L}*(?:(?![I\u00c9])\\p{Lu}|[b-df-hj-np-tv-z]|(?![IXC])(\\p{Lu})\\1)\\.\\P{L}*$"
  x[which(stringr::str_detect(x, single))] <- ""
  x
}

# Words written together. Brackets that open and close inside a token are not a
# break: menino(s), or feet in a transcription. Before a capitalized word they
# are: Paris(France). A gender ending is not part of the word: aluno(a).
.split_glued <- function(x) {
  x <- x |>
    stringr::str_remove_all("(?<=\\p{L})(?<=[aeo]s?)\\([aeo]s?\\)(?=s?(?!\\p{L}))") |>
    stringr::str_replace_all("[(\\[](?!\\p{Lu}\\p{Ll})([^()\\[\\]]*)[)\\]]", "\\1")
  break_ <- stringr::str_c(
    "(?<=[\\p{L}\\p{M}\\p{N}])[/\\\\|_,;!?()\\[\\]{}\"\u00ab\u00bb\u201c-\u201f\u2012-\u2015\u2022\u2026]+(?=[\\p{L}\\p{N}])",
    "(?<=[\\p{L}\\p{M}\\p{N}][*'\u2019]?)(?!['\u2018\u2019])\\p{P}{2,}(?=[\\p{L}\\p{N}])",
    "(?<=[\\p{L}\\p{M}\\p{N}])[.:](?=\\p{Lu}\\p{Ll})",
    sep = "|"
  )
  .split_tokens(x, break_)
}

# Money (US$5, R$), formulas (n=10, p<0.05), degrees (the C of 25 \u00b0C) and
# whatever has an ordinal sign, which is a number or an abbreviation.
.drop_amounts <- function(x) {
  formula <- stringr::str_detect(x, "[+<=>\u00b1\u00d7\u00f7\u2248\u2260\u2264\u2265]") &
    stringr::str_detect(x, "\\p{N}")
  unit <- stringr::str_detect(x, "[\\p{Sc}\u00ba\u00aa]|\u00b0\\p{L}(?!\\p{L})")
  x[which(formula | unit)] <- ""
  x
}

# Punctuation and symbols, except: the asterisk of a fallback transcription, the
# IPA symbols that Unicode files with the others (rhotic hook, tone letters), the
# degree sign of the French n\u00b0, and an apostrophe between letters, written as
# a straight one.
.strip_punctuation <- function(x) {
  x |>
    stringr::str_remove_all("\\*{2,}") |>
    stringr::str_replace("^\\P{L}*([Nn])\\.?\u00b0\\P{L}*$", "\\1\u00b0") |>
    stringr::str_remove_all(
      "(?!(?<=^[Nn])\u00b0$|[*'\u2018\u2019\u2032`\u00b4\u02b0-\u02ff])[\\p{P}\\p{S}\\p{Cc}\\p{Co}]"
    ) |>
    stringr::str_replace_all(
      "(?<=[\\p{L}\\p{M}\\p{N}*])['\u2018\u2019\u2032`\u00b4]+(?=[\\p{L}\\p{N}])", "'"
    ) |>
    stringr::str_remove_all(
      "(?<![\\p{L}\\p{M}\\p{N}*])'|'(?![\\p{L}\\p{N}])|[\u2018\u2019\u2032`\u00b4]"
    )
}

# A number next to a word is a note number: casa1, 1Este. Anything else with a
# number is not a word: 19th, 1990s, MP3, L2, km2. The square and cubic metre
# symbols stay, because they are entries of the French lexicon.
.drop_numbers <- function(x) {
  ordinal <- "^(?:[IVXLCDM]{2,}(?:e|er|re|\u00e8re|\u00e8me|eme|st|nd|rd|th|\u1d49\u02b3?)|Ier|Xe)$"
  x[which(stringr::str_detect(x, ordinal))] <- ""

  i <- which(stringr::str_detect(x, "\\p{N}") & !x %in% c("m\u00b2", "m\u00b3"))
  before <- stringr::str_remove(x[i], "(?<![\\p{N}*])\\p{N}[\\p{N}*]*$")
  after <- stringr::str_remove(x[i], "^\\p{N}+")
  x[i] <- ifelse(
    .is_noted(before), before,
    ifelse(.is_noted(after) & stringr::str_detect(after, "^\\p{Lu}"), after, "")
  )
  x
}

# What a note number can be attached to: two letters or more, not only
# consonants (mp3, 400Hz), and capitals only where a word has them (L2ers, CO2),
# unless it is long enough to be a title in capitals.
.is_noted <- function(x) {
  stringr::str_detect(x, "^[^\\p{Lu}\\p{N}]*(?:\\p{Lu}[^\\p{Lu}\\p{N}]+)*$|^\\p{Lu}{5,}$") &
    stringr::str_detect(x, "^\\*?\\p{L}.*[\\p{L}\\p{M}*]$") &
    !stringr::str_detect(x, "^[b-df-hj-np-tv-xzB-DF-HJ-NP-TV-XZ'*]+$")
}
