#' IPA transcriber
#'
#' Given a string, the function returns its IPA transcription with stress and
#' syllabification. Regex-derived Portuguese, French, and English fallback
#' forms are marked with \code{"*"}.
#' @param word A possible string in its orthographic form
#' @param narrow Boolean. Whether a narrow transcription is desired (default is \code{FALSE})
#' Narrow transcription is only available for Portuguese inputs and will be ignored for other languages
#' @param lg Language. Currently, Portuguese (\code{pt}), French (\code{fr}), Spanish (\code{sp}), Italian (\code{it}), or English (\code{en}) are supported
#' @return The phonemic transcription for the string in question, or \code{NA}
#'   if there is nothing to transcribe: a number, punctuation or a symbol by
#'   itself, or a lone silent letter (\emph{h} in Portuguese and Spanish)
#' @examples
#' ipa(word = "palado")
#' @export

ipa <- function(word, lg = "Portuguese", narrow = FALSE) {
  word <- .clean_unicode(word) |>
    stringr::str_replace_all("\\n", "")
  empty <- stringr::str_squish(word) == ""

  if (stringr::str_to_lower(lg) %in% c("pt", "portuguese")) {
    output <- ipa_pt_vec(word, narrow = narrow) |>
      stringr::str_replace_all("\\.\\s+", " ")
  } else if (stringr::str_to_lower(lg) %in% c("sp", "spanish")) {
    output <- ipa_sp(word) |>
      stringr::str_replace_all("\\.\\s+", " ")
  } else if (stringr::str_to_lower(lg) %in% c("fr", "french")) {
    output <- ipa_fr(word) |>
      stringr::str_replace_all("\\.\\s+", " ")
  } else if (stringr::str_to_lower(lg) %in% c("it", "italian")) {
    output <- ipa_it(word) |>
      stringr::str_replace_all("\\.\\s+", " ")
  } else if (stringr::str_to_lower(lg) %in% c("en", "english")) {
    output <- ipa_en(word) |>
      stringr::str_replace_all("\\.\\s+", " ")
  } else {
    cli::cli_alert_danger(c(
      "Language {.val {lg}} is not supported. ",
      "Currently available: Portuguese, French, Spanish, Italian, and English."
    ))
    return(NA)
  }

  output <- unname(output)
  # Nothing was transcribed: the fallback rules return a bare stress mark. And a
  # superscript number or a degree sign can be looked up (the French symbols for
  # square metre and number) but not transcribed by rule.
  symbol <- stringr::str_detect(word, "[\\p{N}\u00b0]") &
    stringr::str_detect(output, "\\*")
  output[which(!.has_letter(output) | symbol)] <- NA
  output[empty] <- ""
  return(output)
}
