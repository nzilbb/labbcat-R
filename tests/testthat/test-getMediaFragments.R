labbcat.url <- Sys.getenv('TEST_READ_LABBCAT_URL')
username <- Sys.getenv('TEST_READ_LABBCAT_USERNAME')
password <- Sys.getenv('TEST_READ_LABBCAT_PASSWORD')

test_that("getMediaFragments works with vectors", {
    skip_on_cran() # don't run tests that depend on external resource on CRAN
    if (!is.null(labbcatCredentials(labbcat.url, username, password))) skip("Server not available")

    ## simulate some results
    results <- data.frame(
        Transcript=c("AP511_MikeThorpe.eaf", "AP513_Steve.eaf", "AP513_Steve.eaf"),
        Line=c(10.0, 20.0, 30.5),
        LineEnd=c(11.0, 21.5, 31.0))
    
    ## define subdirectory
    subdir <- "test-getMediaFragments"
    
    ## Get a list of fragments
    wav.files <- getMediaFragments(
        labbcat.url, results$Transcript, results$Line, results$LineEnd, path=subdir)
    
    expect_match(wav.files[[1]], "AP511_MikeThorpe__10.000-11.000.wav")
    expect_match(wav.files[[2]], "AP513_Steve__20.000-21.500.wav")
    expect_match(wav.files[[3]], "AP513_Steve__30.500-31.000.wav")

    ## tidy up
    file.remove(wav.files)
    file.remove(subdir)
})

test_that("getMediaFragments works with video", {
    skip_on_cran() # don't run tests that depend on external resource on CRAN
    if (!is.null(labbcatCredentials(labbcat.url, username, password))) skip("Server not available")

    ## simulate some results
    results <- data.frame(
        Transcript=c("AP511_MikeThorpe.eaf", "AP513_Steve.eaf", "AP513_Steve.eaf"),
        Line=c(10.0, 20.0, 30.5),
        LineEnd=c(11.0, 21.5, 31.0))
    
    ## define subdirectory
    subdir <- "test-getMediaFragments"
    
    ## Get a list of fragments
    mp4.files <- getMediaFragments(
        labbcat.url, results$Transcript, results$Line, results$LineEnd, path=subdir,
        mime.type="video/mp4", track.suffix="_mediapipe")
    
    expect_match(mp4.files[[1]], "AP511_MikeThorpe_mediapipe__10.000-11.000.mp4")
    expect_match(mp4.files[[2]], "AP513_Steve_mediapipe__20.000-21.500.mp4")
    expect_match(mp4.files[[3]], "AP513_Steve_mediapipe__30.500-31.000.mp4")

    ## tidy up
    file.remove(mp4.files)
    file.remove(subdir)
})
