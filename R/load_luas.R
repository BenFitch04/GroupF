
#' Load LUAS GTFS data from Transport for Ireland
#'
#' Downloads and loads the LUAS General Transit Feed Specification (GTFS)
#' data from Transport for Ireland. The ZIP file is extracted and each
#' text file is imported as a separate data frame.
#'
#' @param url The URL to locate and download the LUAS GTFS data.
#' Defaults to the Transport for Ireland LUAS dataset.
#'
#' @return An object of class "luas_gtfs", containing a named list
#' of data frames representing the individual GTFS datasets.
#'
#' @references
#' \url{https://www.transportforireland.ie/transitData/Data/GTFS_LUAS.zip}
#'
#' @export

load_luas <- function(url = "https://www.transportforireland.ie/transitData/Data/GTFS_LUAS.zip"){
  
  ##download the ZIP file
  zip_file <- tempfile(fileext = ".zip")
  ##temporary file locations for the download
  
  download_status <- utils::download.file(url,
    destfile = zip_file, quiet = TRUE)
  ##quiet: suppress download messages
  
  ##error with download
  if (download_status != 0) {
    stop("Unable to download the LUAS GTFS data.")}
  
  ##temporary directory for extracted files
  extract_dir <- tempfile("luas_gtfs_")
  dir.create(extract_dir)
  
  #delete temporary files when the function finishes
  on.exit(unlink(c(zip_file, extract_dir), recursive = TRUE))
  
  ##extract ZIP 
  utils::unzip(zip_file, exdir = extract_dir)
  
  ##find all text files in the extracted folder
  files <- list.files(extract_dir,  pattern = "\\.txt$",
    full.names = TRUE,recursive = TRUE)
  
  ##error with extraction
  if (length(files) == 0) {
    stop("No text files found in the downloaded ZIP file.")}
  
  ##read each text file into R
  output <- lapply(files, function(file) {
    
    data <- utils::read.csv(file)
    
    ##change non-ID columns to their appropriate data types
    id_cols <- grepl("_id$|_code$", names(data), ignore.case = TRUE)
    
    #columns that are NOT id or code columns
    data[!id_cols] <- lapply(data[!id_cols],
                             utils::type.convert)
    
    return(data)})
  
  ##give each dataset a meaningful name in lowercase
  names(output) <- tolower(
    sub("\\.txt$", "", basename(files), ignore.case = TRUE))
  
  ##check if essential GTFS datasets are here
  required <- c("agency", "stops", "routes", "trips", "stop_times")
  
  missing <- setdiff(required, names(output))
  
  ##error
  if (length(missing) > 0) {
    stop("Missing required GTFS files: ",
      paste(missing, collapse = ", "))}

  
  ##give output a custom class
  class(output) <- c("luas_gtfs", "list")

  return(output)
}
