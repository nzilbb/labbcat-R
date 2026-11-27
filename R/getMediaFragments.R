#' Gets media fragments from 'LaBB-CAT'.
#'
#' This extracts media samples, WAV files by default, but other media types like
#' MP4 video may be supported if the media is available in the corpus.
#'
#' @param labbcat.url URL to the LaBB-CAT instance
#' @param ids The transcript ID (transcript name) of the recording, or
#'   a vector of transcript IDs. 
#' @param start.offsets The start time in seconds, or a vector of start times.
#' @param end.offsets The end time in seconds, or a vector of end times.
#' @param track.suffix The track suffix of the media.
#' @param mime.type Content-type of the media. Defaults to 'audio/wav' but can specify
#'   other media types, e.g. 'video/mp4'.
#' @param sample.rate Optional sample rate in Hz (supported only when
#'   mime.type == 'audio/wav') - if a positive integer, then the result is a mono
#'   file with the given sample rate.
#' @param channel Optional channel to extract (supported only when
#'   mime.type == 'audio/wav') - 0 for left, 1 for right.
#' @param path Optional path to directory where the files should be saved.
#' @param no.progress TRUE to suppress visual progress bar. Otherwise, progress bar will be
#'   shown when interactive().
#' @return The name of the file, which is saved in the current
#'   directory, or a list of names of files, if multiple
#'   id's/start's/end's were specified 
#'
#'   If a list of files is returned, they are in the order that they
#'   were returned by the server, which *should* be the order that
#'   they were specified in the id/start/end lists.
#' 
#' @seealso
#'   - [fragmentMedia]
#' @examples
#' \dontrun{
#' ## Get the 5 seconds starting from 10s after the beginning of a recording
#' wav.file <- getMediaFragments(labbcat.url, "AP2505_Nelson.eaf", 10.0, 15.0, path="samples")
#' 
#' ## Get the 5 seconds starting from 10s as a mono 22kHz file
#' wav.file <- getMediaFragments(labbcat.url, "AP2505_Nelson.eaf", 10.0, 15.0,
#'                               mime.type="audio/wav", sample.rate=22050)
#' 
#' ## Load some search results previously exported from LaBB-CAT
#' results <- read.csv("results.csv", header=T)
#' 
#' ## Get fragment audio files
#' wav.files <- getMediaFragments(
#'               labbcat.url, results$Transcript, results$Line, results$LineEnd)
#' 
#' ## Get 'mediapipe' video fragments
#' mp4.files <- getMediaFragments(
#'               labbcat.url, results$Transcript, results$Line, results$LineEnd,
#'               mime.type="video/mp4", track.suffix="_mediapipe")
#' }
#' @keywords sample sound fragment wav video
#' 
getMediaFragments <- function(labbcat.url, ids, start.offsets, end.offsets,
                              track.suffix = "", mime.type = "audio/wav",
                              path="", no.progress=FALSE,
                              sample.rate = NULL, channel = NULL) {
    
    dir = path
    if (length(ids) > 1) { ## multiple fragments
        ## save fragments into their own directory
        if (stringr::str_length(dir) == 0) dir <- "fragments"
    }
    if (stringr::str_length(dir) > 0) { ## directory is specified
        ## if it wasn't explicitly specified...
        if (file.exists(dir) && stringr::str_length(path) == 0) { 
            ## ensure it's a new directory by adding a number
            n <- 1
            new.dir = paste(dir,"(",n,")", sep="")
            while (file.exists(new.dir)) {
                n <- n + 1
                new.dir = paste(dir,"(",n,")", sep="")
            } # next try
            dir <- new.dir
        }
        if (!file.exists(dir)) dir.create(dir)
        ## add trailing slash if there isn't one
        if (!grepl(paste("\\", .Platform$file.sep, "$", sep=""), dir)) {
            dir <- paste(dir, .Platform$file.sep, sep="")
        }
    }

    pb <- NULL
    if (interactive() && !no.progress && length(ids) > 1) {
        pb <- txtProgressBar(min = 0, max = length(ids), style = 3)        
    }

    ## loop through each triple, getting fragments individually
    ## (we could actually pass the lot to LaBB-CAT in one go and get a ZIP file back
    ##  but then we can't be sure the results contain a row for every fragment specified
    ##  and we can't display a progress bar)
    file.names = c()
    r <- 1
    for (graph.id in ids) {
        parameters <- list(
            id=graph.id, start=start.offsets[r], end=end.offsets[r],
            mimeType=mime.type, trackSuffix=track.suffix)
        if (!is.null(sample.rate)) parameters$sampleRate <- sample.rate
        if (!is.null(channel)) parameters$channel <- channel
        ext = strsplit(mime.type, "/")[[1]][[2]]
        file.name <- paste0(dir, stringr::str_replace(graph.id, "\\.[^.]+$",""), "__", start.offsets[r], "-", end.offsets[r], ".", ext)

        tryCatch({
            resp <- http.post(labbcat.url, "api/media/fragments", parameters, file.name)
            if (httr::status_code(resp) != 200) { # 200 = OK
                print(paste("ERROR: ", httr::http_status(resp)$message))
                if (httr::status_code(resp) != 404) { # 404 means the audio wasn't on the server
                    ## some other error occurred so print what we got from the server
                    print(readLines(file.name))
                }
                file.remove(file.name)
                file.name <<- NULL
            } else {
                content.disposition.filename <- fileNameFromContentDisposition(
                    as.character(httr::headers(resp)["content-disposition"]))
                if (!is.null(content.disposition.filename)
                    && file.name != content.disposition.filename) {
                    ## file name is specified, so use it
                    final.file.name <- paste(dir, content.disposition.filename, sep="")
                    file.rename(file.name, final.file.name)
                    file.name <- final.file.name
                }
            }
        }, error = function(e) {
            print(paste("ERROR:", e))
            file.name <<- NULL
        })
        file.names <- append(file.names, file.name)
        
        if (!is.null(pb)) setTxtProgressBar(pb, r)
        r <- r+1
    } ## next row
    if (!is.null(pb)) close(pb)
    return(file.names)   
}
