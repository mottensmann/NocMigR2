#' Processing data analysed using BirdNET-Analyzer
#'
#' @inheritParams BirdNET_results2txt
#' @param meta optional. data.frame with recording metadata
#' @param am_config logical. attempt to read Audiomoth configuration file if TRUE
#' @param model One of \code{c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')}
#' @examples
#' \dontrun{BirdNET(path = "Path to files")}
#' @import magrittr
#' @export
#'
BirdNET <- function(path = NULL,
                    recursive = FALSE,
                    meta = NULL,
                    am_config = FALSE,
                    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {

  if (!dir.exists(path)) stop("provide valid path")
  model <- match.arg(model)

  # Load existing workbook
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    xlsx <- 'BirdNET.xlsx'
  } else if (model == 'Perch v2') {
    xlsx <- 'Perch.xlsx'
  }

  ## Summarise and tidyup BirdNET results
  ## list files and handle case sensitivity
  wavs <- list.files(path = path, pattern = ".WAV",
                     ignore.case = T, recursive = recursive, full.names = T)

  ## erase empty files causing trouble downstream ...
  BirdNET_tidyup(path = path, recursive = recursive)

  ## check for directories
  dirs <- list.dirs(path)
  dirs2 <- stringr::str_remove(dirs, pattern = path)
  if (any(dirs2 == 'extracted')) {
    warning("Detected folder", dirs[which(dirs2 == "extracted")], ".Ignore all wave files in this folder!\n")
  }
  if (any(dirs2 == 'corrupted_waves')) {
    warning("Detected folder", dirs[which(dirs2 == "corrupted_waves")], ".Ignore all wave files in this folder!\n")
  }

  ## exclude folder extracted if present
  wavs <- stringr::str_subset(wavs, "extracted", negate = TRUE)
  wavs <- stringr::str_subset(wavs, "corrupted_waves", negate = TRUE)


  ## obtain duration of last file to get end of recording period
  last.audio <- tuneR::readWave(max(wavs), header = TRUE)
  last.audio <- last.audio$samples/last.audio$sample.rate

  wavs <- sapply(wavs, function(x) {
    out <- stringr::str_split(x, "/")[[1]]
    as.character(out[length(out)])
  })
  times <- RecreateDateTime(wavs)
  from <- min(times)
  to <- max(times) + last.audio
  ## check formatting issue at time 00:00:00 and add one second
  if (nchar(as.character(to)) == 10) to <- to + 1

  ## Estimat total recording duration
  message("Calculate total duration of ", length(wavs), " recordings:")
  duration <- total_duration(path = path, recursive = recursive)[["duration"]]
  message("Recording duration ", duration, "\n")

  ## 2.) Tweak labels
  BirdNET_results <- BirdNET_results2txt(path = path, recursive = recursive, model = model)
  BirdNET_table <- BirdNET_table(path = path, recursive = recursive, model = model)

  ## 3.) list records
  Records <- data.frame(
    Taxon =  BirdNET_results$label2,
    Detector = dplyr::case_when(model == 'BirdNET v2.4' ~ 'BirdNET',
                                model == 'BirdNET v3.0' ~ 'BirdNET',
                                model == 'Perch v2' ~ 'Perch',
                                TRUE ~ model),
    ID = NA,
    T1 = lubridate::as_datetime(BirdNET_results$Start +  BirdNET_results$t1),
    T2 = lubridate::as_datetime(BirdNET_results$Start +  BirdNET_results$t2),
    Score = BirdNET_results$Score,
    Verification = NA,
    Correction = NA,
    Quality = NA,
    Comment = NA,
    T0 = lubridate::as_datetime(BirdNET_results$Start),
    File =  BirdNET_results$file)

  if (is.null(meta)) {
    out <- list(
      Records = Records,
      Meta = data.frame(From = from,
                        To = to,
                        Duration = duration))
  } else {

    meta[["From"]] <- from; meta[["To"]] <- to; meta[["Duration"]] <- duration

    if (isTRUE(am_config)) {
      ## Check: AudioMoth
      if (file.exists(file.path(path, 'CONFIG.txt'))) {
        am <- audiomothConfig(filename = file.path(path, 'CONFIG.txt'))
        meta <- meta %>%
          dplyr::mutate(
            `Device ID` = trimws(am$Value[am$Key == 'Device ID']),
            Hz = trimws(am$Value[am$Key == 'Sample rate (Hz)']),
            Gain = trimws(am$Value[am$Key == 'Gain']),
            Sleep = trimws(am$Value[am$Key == 'Sleep duration (s)']),
            Rec = trimws(am$Value[am$Key == 'Recording duration (s)']),
            Filter = trimws(am$Value[am$Key == 'Filter']))
        ## check: SongMeter -- diagnosed by summary.txt file
      } else if (length(list.files(path, pattern = '_Summary.txt')) == 1) {
        ## read GUANO meta_data
        gm <- guano(file = names(wavs[1]))
        meta <- meta %>%
          dplyr::mutate(
            `Device ID` = gm[["Serial"]],
            Hz          = gm[["Samplerate"]],
            Gain        = jsonlite::fromJSON(gm[["WA|Song Meter|Audio settings"]])[["gain"]],
            Sleep       = NA,
            Rec         = NA,
            Filter      = NA)
      } else {
        meta <- meta %>%
          dplyr::mutate(
            `Device ID` = NA,
            Hz = NA,
            Gain = NA,
            Sleep = NA ,
            Rec = NA ,
            Filter = NA)
      }
    }

    out <- list(Records = Records, Meta = meta)
  }

  ## export to xlsx file
  openxlsx2::write_xlsx(x = out, file = file.path(path, xlsx), overwrite = T, na = '')
  message("Format ", file.path(path, xlsx))
  reformat_xlsx(path = path, model = model)
  message("Created ", file.path(path, xlsx), "\n")

  ## check for slashes in file names and repair
  check <- BirdNET_name_repair(path = path, model = model)
  if (nrow(check) >= 1) warning("Repaired Taxon names containing slahses '/', replaced by '-'.\n", check)
  return(out)
}

#' Cleanup folder: \strong{This will delete all files!}
#'
#' @description
#' Removes all files in a folder
#'
#' @param path path
#' @param cleanup logical. defaults to FALSE. Set to TRUE to actually remove files!
#' @export
#'
BirdNET_cleanup <- function(path = NULL, cleanup = FALSE) {
  if (isTRUE(cleanup)) {
    files <- list.files(path = path,
                        full.names = TRUE,
                        recursive = TRUE)
    unlink(files)
    subdir <- list.dirs(path, recursive = F)
    unlink(subdir, recursive = T)
  }
}

#' Extract events from BirdNET results files
#'
#' @description
#' Extracts short segments around events detected using AI-based classification.
#' A file link is added to the corresponding xlsx database (`BirdNET.xlsx` or `Perch.xlsx`).
#' For validation purposes, up to 10 events are picked randomly for each taxon and indicated
#' keyword 'validate' in the Quality column (outdated name, will be reamed at some point).
#'
#' The function can only run once results were formated with \code{BirdNET()}
#'
#' @param path path. Relative path will be converted to absolute path.
#' @param output path to write wav files
#' @param nmax maximum number of segments per taxon. defaults to NULL
#' @param nval maximum number of segments per taxon to validate. defaults to 10
#' @param sec seconds before and after target to extract
#' @param hyperlink optional. Insert hyper-link to audio file in .xlsx document. Only if records are not filtered.
#' @inheritParams BirdNET
#' @export
#'
BirdNET_extract <- function(
    path = NULL,
    nmax = NULL,
    nval = 10,
    sec = 1,
    output = NULL,
    hyperlink = F,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {

  ## binding global variables
  name <- NA

  model <- match.arg(model)

  # Load workbook
  if (model %in%    c('BirdNET v2.4', 'BirdNET v3.0')) {
    my_xlsx <-        'BirdNET.xlsx'
    my_pattern <-     'BirdNET.results.txt'

  } else if (model == 'Perch v2') {
    my_xlsx <-        'Perch.xlsx'
    my_pattern <-     'Perch.results.txt'
  }

  if (!dir.exists(path)) stop("provide valid path")
  path <- tools::file_path_as_absolute(path)

  if (!file.exists(file.path(path, my_xlsx))) stop(my_xlsx, " not found")
  xlsx <- readxl::read_xlsx(file.path(path, my_xlsx))

  ## check if BirdNET.xlsx was already formatted with BirdNET_extract
  ## Attempt by all files unique and containing extracted in file name
  if (!any(duplicated(xlsx$File)) & stringr::str_detect(xlsx$File[1], "extracted")) {
    stop(xlsx, " already formatted using BirdNET_extract!. Run again with BirdNET() will override existing data")
  }

  ## create folder per taxon
  if (is.null(output)) output <- file.path(path, "extracted")
  if (!dir.exists(output)) dir.create(output, showWarnings = FALSE)

  silent <- sapply(unique(xlsx[["Taxon"]]), function(one_taxon) {
    if (!dir.exists(file.path(output, one_taxon))) {
      dir.create(file.path(output, one_taxon), showWarnings = FALSE)
    }})

  ## 3.) Extract ...
  message("Extract events") ##-----
  xlsx <- .extract_events(
    xlsx       = xlsx,
    my_pattern = my_pattern,
    my_xlsx    = my_xlsx,
    output     = output,
    sec        = sec,
    nmax       = nmax,
    nval       = nval)

  ## put hyperlink(s) in excel sheet?
  if (isTRUE(hyperlink)) {

    ## open workbook as it is ...
    wb <- openxlsx2::wb_load(file.path(path, my_xlsx))

    # Get number of rows/cols in the sheet
    data <- openxlsx2::read_xlsx(file.path(path, my_xlsx), sheet = 'Records')
    n_rows <- nrow(data) + 1   # +1 for header
    n_cols <- ncol(data)

    ## create hyperlink
    urls_full     <- xlsx[["File"]]
    urls_short    <- basename(xlsx[["File"]])

    ## insert in wb ...
    wb <- openxlsx2::wb_add_data(
      wb = wb,
      sheet = "Records",
      x =  urls_full,
      start_col = which(names(data) == "File"),
      colNames = FALSE,
      start_row  = 2)

    ## insert in wb ...
    wb <- openxlsx2::wb_add_formula(
      wb = wb,
      sheet = "Records",
      dims = openxlsx2::wb_dims(rows = 2:(n_rows), cols = which(names(data) == "File")),
      x = paste0('HYPERLINK("', urls_full, '","', urls_short, '")'),
      array = FALSE)

    openxlsx2::wb_save(wb = wb, file =  file.path(path, my_xlsx))
  } else {
    ## open workbook as it is ...
    wb <- openxlsx2::wb_load(file.path(path, my_xlsx))

    # Get number of rows/cols in the sheet
    data <- openxlsx2::read_xlsx(file.path(path, my_xlsx), sheet = 'Records')
    n_rows <- nrow(data) + 1   # +1 for header
    n_cols <- ncol(data)

    ## create hyperlink
    urls_full     <- xlsx[["File"]]
    urls_short    <- basename(xlsx[["File"]])

    ## insert in wb ...
    wb <- openxlsx2::wb_add_data(
      wb = wb,
      sheet = "Records",
      x =  urls_full,
      start_col = which(names(data) == "File"),
      colNames = FALSE,
      start_row  = 2)

    openxlsx2::wb_save(wb = wb, file =  file.path(path, my_xlsx))
  }

  ## open workbook as it is ...
  wb <- openxlsx2::wb_load(file.path(path, my_xlsx))

  ## insert in wb ...
  wb <- openxlsx2::wb_add_data(
    wb = wb,
    sheet = 1,
    x =  xlsx[["Comment"]],
    start_col = which(names(data) == "Comment"),
    colNames = FALSE,
    start_row  = 2)

  wb <- openxlsx2::wb_add_data(
    wb = wb,
    sheet = 1,
    x =  xlsx[["Quality"]],
    start_col = which(names(data) == "Quality"),
    colNames = FALSE,
    start_row  = 2)
  openxlsx2::wb_save(wb, file.path(path, my_xlsx), overwrite = TRUE)
  reformat_xlsx(path = path, model = model)
}
#' Visualise BirdNET results
#'
#' @param path path to BirdNET.xlsx file
#' @param taxa character
#' @import ggplot2 magrittr
#' @export
BirdNET_figure <- function(path, taxa) {

  ## binding for global variables to please checks ...
  Taxon <- T1 <- CET <- Date <- Stunde <- sunrise <- sunset <- N <- NA
  ## retrieve lat, lon from Meta data if available, otherwise stick to defaults
  meta <- readxl::read_xlsx(path, "Meta")
  lat <- meta[["Lat"]]; lon <- meta[["Lon"]]

  ## create plot
  if (length(taxa) == 1) {
    ## read and format
    df <- readxl::read_xlsx(path, "Records") %>%
      dplyr::filter(Taxon %in% taxa) %>%
      dplyr::mutate(Date = lubridate::date(T1)) %>%
      dplyr::mutate(Stunde = lubridate::hour(T1)) %>%
      dplyr::group_by(Date, Stunde) %>%
      dplyr::summarise(N = length(Stunde))

    ## add sunrise and sunset
    df2 <- suncalc::getSunlightTimes(date = df$Date, lat = lat, lon = lon) %>%
      unique.data.frame() %>%
      dplyr::mutate(sunrise = lubridate::hour(sunrise) + lubridate::minute(sunrise)/60) %>%
      dplyr::mutate(sunset = lubridate::hour(sunset) + lubridate::minute(sunset)/60)
    df <- dplyr::left_join(df, df2, by = c("Date" = "date"))

    ggplot(df, aes(x = Stunde , y = Date, fill = N)) +
      geom_rect(aes(xmin = 0, xmax = sunrise, ymin = min(Date) - .5, ymax = max(Date) + .5),
                fill = "grey15", alpha = .01) +
      geom_rect(aes(xmin = sunset, xmax = 24, ymin = min(Date) - .5, ymax = max(Date) + .5),
                fill = "grey15", alpha = .01) +
      geom_tile(colour = "White") +
      scale_fill_binned(type = 'gradient') +
      geom_text(aes(label = N), col = "White") +
      scale_x_continuous(expand = c(0,0), limits = c(0,23), breaks = seq(0,23,3)) +
      scale_y_date(name = "", date_breaks = 'day', expand = c(0,0)) +
      egg::theme_article() +
      theme(panel.grid.minor.y = element_line(colour = "grey")) +
      labs(title = paste0(taxa, ': Nachweise pro Stunde'),x = "")
  } else {
    ## read and format
    df <- readxl::read_xlsx(path, "Records") %>%
      dplyr::filter(Taxon %in% taxa) %>%
      dplyr::mutate(Date = lubridate::date(T1)) %>%
      dplyr::mutate(Stunde = lubridate::hour(T1)) %>%
      dplyr::group_by(Taxon, Stunde) %>%
      dplyr::summarise(N = length(Stunde)) %>%
      cbind(Date = lubridate::date(meta[["From"]]))

    ## add sunrise and sunset
    df2 <- suncalc::getSunlightTimes(date = df$Date, lat = lat, lon = lon) %>%
      unique.data.frame() %>%
      dplyr::mutate(sunrise = lubridate::hour(sunrise) + lubridate::minute(sunrise)/60) %>%
      dplyr::mutate(sunset = lubridate::hour(sunset) + lubridate::minute(sunset)/60)
    df <- dplyr::left_join(df, df2, by = c("Date" = "date"))
    ## sort taxa
    df$Taxon <- factor(df$Taxon, levels = sort(df$Taxon, decreasing = T) %>% unique())
    ggplot(df, aes(x = Stunde , y = Taxon, fill = N)) +

      geom_tile(colour = "White") +
      scale_fill_binned(type = 'gradient') +
      geom_text(aes(label = N), col = "White") +
      scale_x_continuous(expand = c(0,0), limits = c(0,23), breaks = seq(0,23,3)) +
      egg::theme_article() +
      theme(panel.grid.minor.y = element_line(colour = "grey")) +
      labs(x = "", caption = paste0(meta$From, " - ", meta$To), y = "")
  }

}

#' Hide wav files from BirdNET analyze.py
#'
#' @description
#' Temporarily move all wav file that where already processed, i.e. `BirdNET.results.txt` exists to another location to avoid rerunning analysis by `BirdNET_analyzer`.
#' Ideally, this is coded directly in analyze.py or its auxiliary functions defined in utils.py
#'
#' @param path path
#' @param hidden.path path
#'
#' @export
#'
BirdNET_hide <- function(path, hidden.path) {

  ## binding for global variables to please checks ...
  # end <- sec <- start <- sound.files <- . <- NA

  ## list BirdNET.results.txt files
  BirdNET.results <- list.files(path, recursive = T, pattern = "BirdNET.results.txt", full.names = F)

  ## list audio files
  audio <- list.files(path, recursive = T, pattern = ".WAV", ignore.case = T, full.names = F)

  ## check for corresponding BirdNET.results.txt
  audio <- unlist(lapply(audio, function(x) {
    y <- stringr::str_replace(string = x, pattern = tools::file_ext(x), replacement = "BirdNET.results.txt")
    if (y %in% BirdNET.results) {
      return(x)
    } else {
      return(character())
    }
  }))

  if (length(audio > 0)) {
    ## move files and keep a record
    message("Found", length(audio), " files that were already analysed")
    df <-  data.frame(from = file.path(path, audio),
                      to =  file.path(hidden.path, basename(audio)))
    utils::write.table(df, file = file.path(hidden.path, paste0(basename(path), ".txt")))
    silent <- file.rename(from = df$from, to = df$to)
  }
}


#' Unhide wav files from BirdNET analyze.py
#' @inheritParams BirdNET_hide
#' @export
#'
BirdNET_unhide <- function(path, hidden.path) {
  df <- utils::read.table(file = file.path(hidden.path, paste0(basename(path), ".txt")))
  silent <- file.rename(from = df$to, to = df$from)
}

#' Append manually recovered detections to existing xlsx file
#'
#' @details
#' Reads audacity labels from a text file and adds to BirdNET.xlsx
#'
#'
#' @inheritParams BirdNET
#' @inheritParams BirdNET_extract
#' @param recursive logical
#' @export
#'
BirdNET_man_detec <- function(path, recursive = FALSE) {


  ## check for manual detections
  Records <- BirdNET_labels2results(path = path, recursive = recursive)

  if (nrow(Records) >= 1) {
    openxlsx2::write_xlsx(x = Records,
                          file = file.path(path, "BirdNET2.xlsx"), overwrite = T, na = '')
    BirdNET_extract2(path = path)

    ## now append to BirdNET.xlsx and delete BirdNET2.xlsx
    ## read db if existing ...

    ## read db to detect duplicates before writing ...
    ## openxlsx does not handle format correctly ...
    db1 <- readxl::read_xlsx(path = file.path(path, "BirdNET.xlsx"), sheet = 1)
    ## drop empty rows
    db1 <- db1[rowSums(is.na(db1)) != ncol(db1),]
    db1_rows <- nrow(db1)

    db2 <- readxl::read_xlsx(path = file.path(path, "BirdNET2.xlsx"), sheet = 1)
    ## drop empty rows
    db2 <- db2[rowSums(is.na(db2)) != ncol(db2),]

    if ("png" %in% names(db1) & !"png" %in% names(db2)) {
      db2[["png"]] <- NA
    }

    if (any(duplicated(db1))) warning("Database contains duplicates!")
    db_new <- try(rbind(db1, db2))
    if (!methods::is(db_new, "try-error")) {
      db_new <- dplyr::bind_rows(db1, db2)
    }


    if (any(duplicated(db_new))) {
      stop("Database already contains entries. Skip")
    }

    ## append db2 to db1
    db1 <- file.path(path, "BirdNET.xlsx")

    ## create hyperlink ... check order?
    class(db2$File) <- "hyperlink"

    if ("png" %in% names(db2)) class(db2$png) <- "hyperlink"

    wb <- openxlsx2::wb_load(db1)
    wb <- openxlsx2::wb_add_data(
      wb = wb,
      sheet = 1,
      x = db2,
      colNames = FALSE,
      start_row  = db1_rows + 2)
    openxlsx2::wb_save(wb, file = db1, overwrite = TRUE)
    unlink(file.path(path, "BirdNET2.xlsx"))
  }

}

#' Write metadata of a recording project
#'
#' @description
#' Add metadata to recording summary. Including
#' (1) Recording location and parameters
#' (2) BirdNET analysis settings
#'
#' @param Lat latitude
#' @param Lon longitude
#' @param Location location name
#' @param Device recording device
#' @param Micro external microphone. default 'none'
#' @param Min_conf min_conf used in BirdNET-Analyzer
#' @param Overlap overlap used in BirdNET-Analyzer
#' @param Sensitivity sensitivity used in BirdNET-Analyzer
#' @param Slist path to slist used in BirdNET-Analyzer. default full model \code{'BirdNET_V2.4'}
#' @return data frame
#' @export
#'
BirdNET_meta <- function(
    Location = NA,
    Lat = NA,
    Lon = NA,
    Device = NA,
    Micro = NA,
    Min_conf = 0.7,
    Overlap = 0,
    Sensitivity = 1.25,
    Slist = "BirdNET_V2.4") {

  # Device <- match.arg(Device)
  # Micro <- match.arg(Micro)

  data.frame(Location,
             Lat,
             Lon,
             From = NA,
             To = NA,
             Duration = NA,
             Device,
             Micro,
             Min_conf,
             Overlap,
             Sensitivity,
             Slist)

}
#' Modify 'BirdNET.results.txt' created by BirdNET-Analyzer
#'
#' @param path path to text files
#' @param recursive logical. Should the listing recurse into directories?
#' @inheritParams BirdNET
#' @description
#' Tweaks audacity labels by composing a string consisting of species name, recording date and time and detection score (e.g. "Blackbird 2023-08-15 [0.89]").
#'
#' @details
#' #' Reads text file containing audacity labels that were created by running the BirdNET analyzer script. Note, specifying rtype 'audacity' is required. Output is reformatted by adding the correct time stamp (estimated from file names) to the detected events. Empty files are ignored
#'
#' @return data frame
#'
#' @keywords internal
#'
BirdNET_results2txt <- function(
    path = NULL,
    recursive = FALSE,
    model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {

  if (!dir.exists(path)) stop("provide valid path")
  model <- match.arg(model)

  # Load existing results.txt files
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    my_pattern    <- 'BirdNET.results.txt'
    my_replacement <- "BirdNET.labels.txt"
  } else if (model == 'Perch v2') {
    my_pattern <- 'Perch.results.txt'
    my_replacement <- 'Perch.labels.txt'
  }

  ## Check 'BirdNET.results.txt'
  BirdNET.results.files <- list.files(path = path,
                                      pattern = my_pattern,
                                      full.names = T,
                                      recursive = recursive)

  empty_files <- as.logical((sapply(BirdNET.results.files, file.size) == 0))

  if (any(empty_files == TRUE)) {
    unlink(BirdNET.results.files[empty_files == TRUE])
    BirdNET.results.files <- BirdNET.results.files[which(empty_files == FALSE)]
  }


  if (length(BirdNET.results.files) >= 1) {
    BirdNET.results.list <- lapply(BirdNET.results.files, read.audacity)
    results <- data.frame()

    for (i in 1:length(BirdNET.results.files)) {
      BirdNET.results.df <- BirdNET.results.list[[i]]
      BirdNET.results.df$Score <- round(BirdNET.results.df$Score, 3)
      ## prepare head
      BirdNET.results.df$x <- sapply(BirdNET.results.df$file, function(x) {
        out <- stringr::str_split(x, "/")[[1]]
        as.character(out[length(out)])
      })

      ## Get recording time from head
      BirdNET.results.df$Start <- RecreateDateTime(BirdNET.results.df$x)

      ## extract common name form label
      BirdNET.results.df$label2 <- sapply(BirdNET.results.df$label, function(x) {
        t <- stringr::str_split(x, ", ")[[1]]
        return(t[length(t)])
      })

      ## check for special case: 00:00:00 & t1 = 0
      if (any(BirdNET.results.df$t1 == 0)) {
        indices <- which(BirdNET.results.df$t1 == 0)
        for (ii in indices) {
          time.sum <-
            lubridate::hour(BirdNET.results.df$Start[ii]) +
            lubridate::minute(BirdNET.results.df$Start[ii]) +
            lubridate::second(BirdNET.results.df$Start[ii])
          if (time.sum == 0) BirdNET.results.df$t1[ii] <- 1
        }
      }

      BirdNET.results.df$labelNEW <- paste(
        BirdNET.results.df$label2,
        BirdNET.results.df[["Start"]] + BirdNET.results.df[["t1"]],
        "[", BirdNET.results.df[["Score"]],"]")

      ## write to file
      seewave::write.audacity(
        x = data.frame(
          label = BirdNET.results.df[["labelNEW"]],
          t1 = BirdNET.results.df[["t1"]],
          t2 = BirdNET.results.df[["t2"]]),
        filename = stringr::str_replace(string = BirdNET.results.df$file[1],
                                        pattern = my_pattern ,
                                        replacement = my_replacement))
      results <- rbind(results, BirdNET.results.df)
    }


  } else {
    stop("Did not find any ", my_pattern,  " files!")
  }
  return(results)
}

#' Create custom species list by picking species from `BirdNET_GLOBAL_6K_V2.4_Labels`
#'
#' @description
#' Loads \strong{BirdNET_GLOBAL_6K_V2.4_Labels} from [BirdNET-Analyzer](https://github.com/kahst/BirdNET-Analyzer/tree/main/labels/V2.4) and filters for target species.
#'
#' @details
#' Requires that BirdNET_GLOBAL_6K_V2.4_Labels are locally available. The easiest way is to simply clone the entire [BirdNET-Analyzer] (https://github.com/kahst/BirdNET-Analyzer) repository. Alternatively manually download the needed folders [checkpoints/V2.4](https://github.com/kahst/BirdNET-Analyzer/tree/main/checkpoints/V2.4) and [labels/V2.4](https://github.com/kahst/BirdNET-Analyzer/tree/main/labels/V2.4) and save them within one directory, maintaining the original subfolders.
#'
#' @param names species names as character vector. Either scientific name or common names according to specific \code{lang}.
#' @param sciNames logical. default \code{FALSE}
#' @param lang Two-letter language code denoting a label file available for [BirdNET_Global_6K_V2.4](https://github.com/kahst/BirdNET-Analyzer/tree/main/labels/V2.4)
#' @param BirdNET_path path to BirdNET-Analyzer.
#' @param species_list path for exporting the species list
#' @param .write_text logical. defaults to \code{TRUE}
#' @return data frame
#' @examples
#' \dontrun{BirdNET_species.list(names = c("Accipiter nisus"), sciNames = T, .write_text = F)}
#'
#' @export
#'
BirdNET_species.list <- function(
    names = NULL,
    sciNames = FALSE,
    lang = 'de',
    BirdNET_path = "../BirdNET-Analyzer/",
    species_list = "my_custom_species_list.txt",
    .write_text = TRUE) {

  ## check function call
  if (is.null(names)) stop("Specfiy a character vector of target species")
  if (nchar(lang) > 2) {
    stop("Specify a two-letter langugage code: ", lang, " does not work")
  } else {
    ## force to lower-case
    lang <- tolower(lang)

    ## try to find corresponding labels
    path2labels_en <- file.path(
      BirdNET_path, 'checkpoints/V2.4',
      paste0('BirdNET_GLOBAL_6K_V2.4_Labels', ".txt"))

    if (!file.exists(path2labels_en)) {
      stop("Trying to access ", path2labels_en, " failed!")
    } else {
      labels_en <- utils::read.delim(path2labels_en, sep = "_", col.names = c("sciName", "comName"))
    }

    if (lang != "en") {
      path2labels_xy <- file.path(
        BirdNET_path, 'labels/V2.4',
        paste0('BirdNET_GLOBAL_6K_V2.4_Labels_', lang, ".txt"))

      if (!file.exists(path2labels_xy)) {
        stop("Trying to access ", path2labels_xy, " failed!")
      }  else {
        labels_xy <- utils::read.delim(path2labels_xy, sep = "_", col.names = c("sciName", "comNameXY"))
      }

      labels <- dplyr::left_join(labels_en, labels_xy, by = "sciName")

    } else {
      labels <- labels_en
      names(labels)[2] <- "comNameXY"
    }

    ## subset according to name vector

    if (isFALSE(sciNames)) {
      ## subset species list
      comNameXY <- NA
      df <- dplyr::filter(labels, comNameXY %in% names)
    } else {
      sciName <- NA
      df <- dplyr::filter(labels, sciName %in% names)
    }
    df <- df[,c("sciName", "comName")]

    ## write to file
    if (isTRUE(.write_text)) utils::write.table(x = df, sep = "_", col.names = FALSE, row.names = FALSE, file = species_list, quote = FALSE)
    return(df)
  }
}
#' Performs a cleanup of sound archives
#'
#' @details
#' This function is called once files were analysed using BirdNET-Analyzer. Then empty BirdNET.results files are erased as well as wave files containing no audio
#'
#'
#' @inheritParams BirdNET_results2txt
#' @export
#'
BirdNET_tidyup <- function(path, recursive, model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {


  model <- match.arg(model)

  # Load existing workbook
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    my_pattern    <- 'BirdNET.results.txt'
  } else if (model == 'Perch v2') {
    my_pattern <- 'Perch.results.txt'
  }

  ## find results files
  BirdNET.results.files <- list.files(path = path,
                                      pattern = my_pattern,
                                      full.names = T,
                                      recursive = recursive)
  ## identify empty files ...
  empty_files <- as.logical((sapply(BirdNET.results.files, file.size) == 0))
  ## erase ...
  if (any(empty_files == TRUE)) {
    unlink(BirdNET.results.files[empty_files == TRUE])
    BirdNET.results.files <- BirdNET.results.files[which(empty_files == FALSE)]
  }

  # ## identify empty recordings ...
  wavs <- list.files(path = path, pattern = ".WAV",
                     ignore.case = T, recursive = recursive, full.names = T)
  wavs.size <- file.size(wavs)

  if (any(wavs.size == 0)) {
    message("Found empty sound files - unlink ", length(wavs[wavs.size == 0]), " files\n")
    unlink(wavs[wavs.size == 0])
  }

  ## check for invalid RIFF file of type WAVE
  riff.check <- data.frame(file = wavs, status = sapply(wavs, check_wav_header))
  corrupt <- riff.check[riff.check$status == "invalid",]
  if (nrow(corrupt) > 0) {
    dest_dir <- file.path(path, "corrupted_waves")
    dir.create(dest_dir, showWarnings = FALSE)
    warning('Moving Invalid files to ', dest_dir, ':\n', corrupt[["file"]], '\n')
    success <- file.copy(
      from = corrupt[["file"]],
      to = file.path(dest_dir, basename(corrupt[["file"]])),
      overwrite = FALSE)
    invisible(file.remove(corrupt[["file"]][success]))
  }
}

#' Cleanup taxon names to avoid problems when specifying path
#'
#' @description
#' Fix the slash '/' in the taxon name and replace by a minus '-'-
#'
#' @param path path
#' @inheritParams BirdNET
#' @keywords internal
#'
BirdNET_name_repair <- function(path, model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {

  model <- match.arg(model)

  # Load existing workbook
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    xlsx    <- 'BirdNET.xlsx'
  } else if (model == 'Perch v2') {
    xlsx <- 'Perch.xlsx'
  }

  xlsx_path <- file.path(path, xlsx)
  wb <- openxlsx2::wb_load(xlsx_path)
  df <- readxl::read_xlsx(xlsx_path)

  Taxon <- NA

  check <- dplyr::filter(df, grepl("/", Taxon))

  if (nrow(check) > 1) {
    df[['Taxon']] <- gsub("/", "-", df[['Taxon']], fixed = TRUE)
    wb <- openxlsx2::wb_add_data(
      wb,
      sheet = 1,
      x = df$Taxon,
      start_col = which(names(df) == "Taxon"),
      start_row  = 2,
      colNames = FALSE)
    openxlsx2::wb_save(wb, xlsx_path)
    return(data.frame(old = check[["Taxon"]],
                      new = gsub("/", "-", check[['Taxon']], fixed = TRUE)))
  } else {
    return(data.frame())
  }
}

#' Data frame of BirdNET detections
#'
#' @param path path
#'
#' @import magrittr
#' @inheritParams BirdNET_results2txt
#' @keywords internal
#'
BirdNET_table <- function(path = NULL, recursive = FALSE, model = c('BirdNET v2.4', 'BirdNET v3.0', 'Perch v2')) {
  if (!dir.exists(path)) stop("provide valid path")

  ## binding for global variables to please checks ...
  label <- time <- species <- hour <- . <- Taxon <- NA

  model <- match.arg(model)

  # Load existing workbook
  if (model %in% c('BirdNET v2.4', 'BirdNET v3.0')) {
    my_pattern <- "BirdNET.labels.txt"
  } else if (model == 'Perch v2') {
    my_pattern <- 'Perch.labels.txt'
  }

  # 0.) Check 'BirdNET.results.txt'
  BirdNET.results.files <- list.files(path = path,
                                      pattern = my_pattern,
                                      full.names = T,
                                      recursive = recursive)


  if (length(BirdNET.results.files) >= 1) {
    # read audacity marks
    if (interactive()) {
      message("Read ", model,  " results:")
      df <- pbapply::pblapply(BirdNET.results.files,
                              readr::read_delim,
                              delim = "\t",
                              progress = FALSE,
                              show_col_types = FALSE,
                              col_names = c("start", "end", "label")) %>%
        do.call("rbind",.)
      message("Retrieved ", nrow(df), " events\n")
    } else {
      df <- lapply(BirdNET.results.files,
                   readr::read_delim,
                   delim = "\t",
                   progress = FALSE,
                   show_col_types = FALSE,
                   col_names = c("start", "end", "label")) %>%
        do.call("rbind",.)
    }

    ## split label into single variables
    df <- df %>%
      dplyr::mutate(
        species = stringr::str_extract(label, "^.*(?=\\s\\d{4}-\\d{2}-\\d{2})"),
        date    = as.Date(stringr::str_extract(label, "\\d{4}-\\d{2}-\\d{2}")),
        time    = as.POSIXct(stringr::str_extract(label, "\\d{2}:\\d{2}:\\d{2}"),
                             format = "%H:%M:%S"),
        score   = as.numeric(stringr::str_extract(label, "\\d+\\.\\d+(?=\\s*\\])")),
        hour = lubridate::hour(time))

    output <- df

    # count per day
    records.day <- df[,c("species", "date")] %>%
      dplyr::group_by(species, date) %>%
      dplyr::summarise(n = dplyr::n())

    # count per hour
    df <- df[,c("species", "hour")] %>%
      dplyr::group_by(species, hour) %>%
      dplyr::summarise(n = dplyr::n())


    df[["species"]] <- factor(x = df[["species"]],
                              levels = unique(as.character(sort(df$species, decreasing = TRUE))))

    results <- list(records.all = output[,c("species", "date", "time")],
                    records.day = records.day,
                    records.hour = df)
  } else {
    results <- list()
  }
  return(results)
}

### Internal function ----------------------------------------------------------
#' Select events, allowing to define a maximum using \code{nmax} for each \code{taxon}
#'
#' @param df data frame
#' @param x selected taxon
#' @inheritParams birdNET_extract nmax
#' @param nval integer
#' @keywords internal
#' @noRd
.select_events <- function(df, x, nmax = NULL, nval = NULL) {
  ## find all events
  rows <- which(df[["Taxon"]] == x)
  ## set comment to indicate extracted
  if (!is.null(nmax)) {
    ## events > nmax
    if (length(rows) > nmax) {
      picked <- sample(rows, nmax)
    } else {
      picked <- rows
    }
  } else {
    picked <- rows
  }
  df[["Comment"]][picked] <- "Event extracted"

  ## indicate validate
  if (!is.null(nval)) {
    ## events > nmax
    if (length(picked) > nval) {
      picked <- sample(picked, nval)
    } else {
      picked <- rows
    }

  } else {
    picked <- rows
  }
  df[["Quality"]][picked] <- 'Validate !'
  return(df[rows,])
}

#' Extract events
#' @param xlsx data frame
#' @param my_xlsx character
#' @param my_pattern character
#' @inheritParams birdNET_extract nmax
#' @param nval integer
#' @noRd
.extract_events <- function(xlsx, nmax = NULL, nval = 10, my_xlsx, my_pattern, output, sec = 1) {

  Comment <- NA
  xlsx[['rownum']] <- 1:nrow(xlsx)
  ## Subset nmax events to extract and pick nval to validate
  df <- lapply(unique(xlsx[["Taxon"]]), .select_events, df = xlsx, nmax = nmax, nval = nval)
  df <- do.call("rbind", df)
  df <- df[order(df$rownum),]

  selected_rows <-
    sort(dplyr::filter(df, Comment == "Event extracted")[["rownum"]])

  ## extract selected events
  out <- pbapply::pblapply(selected_rows, function(r) {

    ## find wav file
    wav <- stringr::str_replace(df[[r, "File"]], my_pattern, "WAV")
    format <- ".WAV"

    if (!file.exists(wav)) {
      ## check lower-case
      wav <- stringr::str_replace(df[[r, "File"]], my_pattern, "wav")
      format <- ".wav"
    }

    if (!file.exists(wav)) stop(wav, "not found")

    ##  select event time stamps
    t0 <- df[[r, "T0"]]; t1 <- df[[r, "T1"]]; t2 <- df[[r, "T2"]]

    ## create a suitable file name
    name <- file.path(
      output,
      df[r, "Taxon"],
      paste0(
        df[[r, "Taxon"]], "_",
        trimws(stringr::str_replace_all(
          as.character(t1), c(":" = "", "-" = "", " " = "_"))), format))

    ## add buffer around event
    from = as.numeric(difftime(t1, t0, units = "secs")) - sec
    if (from < 0) from <- 0
    to = as.numeric(difftime(t2, t0, units = "secs")) + sec
    if (to > t2) to <- t2

    ## extract event
    event <- tuneR::readWave(
      filename = wav,
      from = from,
      to = to,
      units = "seconds")

    ## export audio segments
    tuneR::writeWave(
      object = event,
      filename = name)
    df[[r, 'File']] <- name
    return(df[r, ])
  })
  out <- do.call('rbind', out)

  ## Update xlsx file content
  xlsx[out[["rownum"]],'File'] <- out[["File"]]
  xlsx[df[["rownum"]], "Comment"] <- df[["Comment"]]
  xlsx[df[["rownum"]], "Quality"] <- df[["Quality"]]

  return(xlsx)
}
