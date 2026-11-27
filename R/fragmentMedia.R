#' Gets media fragments from 'LaBB-CAT'.
#'
#' This is a version of [getMediaFragments] that can have a
#' dataframe of matches piped into it.
#'
#' It gets fragments of media from LaBB-CAT; wav files by default, but video files may
#' be supported if they're available in the corpus.
#' 
#' @param matches A dataframe returned by [getMatches] or [getAllUtterances], identifying
#' the results to which acoustic measurments should be appended. 
#' @param track.suffix The track suffix of the media.
#' @param mime.type Content-type of the media. Defaults to 'audio/wav' but can specify
#'   other media types, e.g. 'video/mp4'.
#' @param sample.rate Optional sample rate in Hz - if a positive
#'   integer, then the result is a mono file with the given sample rate.
#' @param channel Optional channel to extract (supported only when
#'   mime.type == 'audio/wav') - 0 for left, 1 for right.
#' @param path Optional path to directory where the files should be saved.
#' @param no.progress TRUE to suppress visual progress bar. Otherwise, progress bar will be
#'   shown when interactive().
#' @param start.column The column of `matches` containing the start time in seconds.
#' @param end.column The column of `matches` containing the end time in seconds.
#' @param labbcat.url URL to the LaBB-CAT instance (instead of inferring it from `matches`).
#' @return `matches` with the acoustic measurements appended as new columns.
#' 
#' @seealso
#'   - [getMediaFragments]
#'   - [processWithPraat]
#'   - [getMatches]
#' @examples
#' \dontrun{
#' ## Get all tokens of "the"
#' the.tokens <- getMatches(labbcat.url, "the")
#' ## Get a 22kHz sample rate wav file for each matched utterance
#' the.wavs <- the.tokens |> fragmentMedia(sample.rate = 22050)
#' ## Get the 'mediapipe' video for each utterance
#' the.wavs <- the.tokens |> fragmentMedia(track.suffix = "_mediapipe", mime.type="video/mp4")
#' }
#' @keywords praat
#' 
fragmentMedia <- function(matches,
                          track.suffix = "", mime.type = "audio/wav",
                          sample.rate = NULL, path="", no.progress=FALSE,
                          start.column=Line, end.column=LineEnd,
                          labbcat.url=NULL) {
    labbcat.url <- determineLabbcatUrl(labbcat.url, matches)
    if (is.null(labbcat.url)) {
        stop("labbcat.url is NULL and could not be inferred", call.=T)
    }
    return(getMediaFragments(
        labbcat.url, matches$Transcript,
        matches[[deparse(substitute(start.column))]],
        matches[[deparse(substitute(end.column))]],
        track.suffix = track.suffix, mime.type = mime.type,
        path = path, no.progress = no.progress, sample.rate = sample.rate))
}
