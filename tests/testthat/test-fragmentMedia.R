labbcat.url <- Sys.getenv('TEST_READ_LABBCAT_URL')
username <- Sys.getenv('TEST_READ_LABBCAT_USERNAME')
password <- Sys.getenv('TEST_READ_LABBCAT_PASSWORD')

test_that("fragmentMedia works", {
    skip_on_cran() # don't run tests that depend on external resource on CRAN
    if (!is.null(labbcatCredentials(labbcat.url, username, password))) skip("Server not available")

    ## simulate some results
    results <- data.frame(
        Transcript=c("AP511_MikeThorpe.eaf", "AP513_Steve.eaf", "AP513_Steve.eaf"),
        Line=c(10.0, 20.0, 30.5),
        LineEnd=c(11.0, 21.5, 31.0))
    attr(results, "labbcat.url") <- labbcat.url
    
    ## define subdirectory
    subdir <- "test-fragmentMedia"
    
    ## Get a list of fragments
    media.files <- results |> fragmentMedia(path=subdir) 

    expect_match(media.files[[1]], "AP511_MikeThorpe__10.000-11.000.wav")
    expect_match(media.files[[2]], "AP513_Steve__20.000-21.500.wav")
    expect_match(media.files[[3]], "AP513_Steve__30.500-31.000.wav")

    ## tidy up
    file.remove(media.files)
    file.remove(subdir)
})

test_that("fragmentMedia URL inference and column selection works", {
    skip_on_cran() # don't run tests that depend on external resource on CRAN
    if (!is.null(labbcatCredentials(labbcat.url, username, password))) skip("Server not available")

    ## simulate some results
    results <- data.frame(
        Transcript=c("AP511_MikeThorpe.eaf", "AP513_Steve.eaf", "AP513_Steve.eaf"),
        word.start=c(10.0, 20.0, 30.5),
        word.end=c(11.0, 21.5, 31.0))
    results$URL <- paste0(labbcat.url, "transcript?transcript=", results$Transcript)
    
    ## define subdirectory
    subdir <- "test-fragmentMedia"
    
    ## Get a list of fragments
    media.files <- results |>
        fragmentMedia(sample.rate=22050,
                      start.column=word.start,
                      end.column=word.end,
                      path=subdir) 

    expect_match(media.files[[1]], "AP511_MikeThorpe__10.000-11.000.wav")
    expect_match(media.files[[2]], "AP513_Steve__20.000-21.500.wav")
    expect_match(media.files[[3]], "AP513_Steve__30.500-31.000.wav")

    ## tidy up
    file.remove(media.files)
    file.remove(subdir)
})

test_that("fragmentMedia works with video", {
    skip_on_cran() # don't run tests that depend on external resource on CRAN
    if (!is.null(labbcatCredentials(labbcat.url, username, password))) skip("Server not available")

    ## simulate some results
    results <- data.frame(
        Transcript=c("AP511_MikeThorpe.eaf", "AP513_Steve.eaf", "AP513_Steve.eaf"),
        Line=c(10.0, 20.0, 30.5),
        LineEnd=c(11.0, 21.5, 31.0))
    attr(results, "labbcat.url") <- labbcat.url
    
    ## define subdirectory
    subdir <- "test-fragmentMedia"
    
    ## Get a list of fragments
    media.files <- results |>
        fragmentMedia(mime.type="video/mp4", track.suffix="_mediapipe", path=subdir) 

    expect_match(media.files[[1]], "AP511_MikeThorpe_mediapipe__10.000-11.000.mp4")
    expect_match(media.files[[2]], "AP513_Steve_mediapipe__20.000-21.500.mp4")
    expect_match(media.files[[3]], "AP513_Steve_mediapipe__30.500-31.000.mp4")

    ## tidy up
    file.remove(media.files)
    file.remove(subdir)
})

