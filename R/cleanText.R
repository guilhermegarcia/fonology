#' Text cleaner
#'
#' Given a string or a vector of strings, the function tokenizes on whitespace
#' and then strips punctuation, symbols, numbers, stress marks and case,
#' returning a vector of cleaned tokens.
#'
#' The return value is a vector of tokens, so it is generally \emph{not} the
#' same length as the input: a hyphenated form may yield two tokens and an
#' element without letters yields none. Do not call this function
#' inside \code{dplyr::mutate()} on a word-list column, where a changed length
#' is silently recycled against the other columns.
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
#' @section Symbols and numbers:
#' Every token has at least one letter, so a scene break (\code{* * *}), a bullet
#' or a currency sign yields nothing. Superscript numbers are removed, which
#' lets \code{ipa()} find a word that carries a footnote number, and so is the
#' ordinal sign that follows a digit. Three things stay: an asterisk next to a
#' word, because it marks a fallback transcription; the symbols of the IPA, such
#' as the rhotic hook and the tone letters; and the superscript of the square
#' and cubic metre symbols, which have their own entries in the French lexicon.
#'
#' @section Invisible characters:
#' Soft hyphens, zero-width characters and byte-order marks are removed,
#' ligatures (\emph{fi} or \emph{fl} as a single character) are split, and
#' accents typed as separate combining marks are composed, so that text copied
#' from a PDF or a web page matches the lexicons.
#'
#' @param text A string, or a vector of strings already split into words
#' @param hyphen How to treat hyphens and dashes: \code{"split"} (default),
#'   \code{"join"} or \code{"keep"}. See the Hyphens section.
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
#' @export

cleanText <- function(text = "", hyphen = c("split", "join", "keep"),
                      clitics = FALSE, apostrophe = c("remove", "keep")) {
  hyphen <- match.arg(hyphen)
  apostrophe <- match.arg(apostrophe)

  DASHES <- "[-\u2010\u2011\u2012\u2013\u2014\u2015]"

  text <- .clean_unicode(text)

  # Tokenize on whitespace first. Clitic removal, if requested, needs one word
  # at a time, because its pattern is anchored to the end of the string.
  tokens <- stringr::str_split(text, pattern = "\\s+") |> unlist()

  if (isTRUE(clitics)) {
    tokens <- strip_clitic_pt(tokens)
  }

  # Hyphens are handled before punctuation stripping, which would otherwise
  # delete them and silently turn every hyphenated form into "join".
  tokens <- switch(hyphen,
    split = stringr::str_split(tokens, pattern = DASHES) |> unlist(),
    join  = stringr::str_remove_all(tokens, pattern = DASHES),
    keep  = stringr::str_replace_all(tokens, DASHES, "FONOLOGYHYPHEN")
  )

  # Protect lookup/fallback markers before stripping punctuation.
  tokens <- stringr::str_replace_all(tokens, "\\*", "FONOLOGYSTAR")

  if (apostrophe == "keep") {
    tokens <- stringr::str_replace_all(
      tokens, "(?<=\\p{L})['\u2019](?=\\p{L})", "FONOLOGYAPOSTROPHE"
    )
  }

  # A superscript 2 or 3 stays after a lone m: the square and cubic metre
  # symbols are entries of the French lexicon.
  NUMBERS <- "(?<!(?<!\\p{L})m)[\u00b2\u00b3]|(?![\u00b2\u00b3])\\p{N}"

  # Stress marks; the ordinal sign after a digit, then all numbers; symbols,
  # but not the IPA ones (rhotic hook, tone letters):
  tokens <- tokens |>
    stringr::str_remove_all(pattern = "[\u02c8\u02cc]") |>
    stringr::str_remove_all(pattern = "(?<=\\d)\\.?[\u00ba\u00aa]") |>
    stringr::str_remove_all(pattern = NUMBERS) |>
    stringr::str_remove_all(pattern = "(?![\u02b0-\u02ff])\\p{S}")

  # Punctuation:
  output <- stringr::str_remove_all(tokens, "[:punct:]")

  # Restore markers.
  output <- stringr::str_replace_all(output, "FONOLOGYSTAR", "*")
  output <- stringr::str_replace_all(output, "FONOLOGYHYPHEN", "-")
  output <- stringr::str_replace_all(output, "FONOLOGYAPOSTROPHE", "'")

  # Case:
  output <- stringr::str_to_lower(output)

  # A single policy for degenerate tokens, applied at every input length: an
  # element with no letter left is dropped rather than kept as NA. The
  # previous version dropped them for length-1 input and returned NA for
  # longer input, which meant nGramTbl() could receive the literal string "NA".
  output[!is.na(output) & .has_letter(output)]
}
