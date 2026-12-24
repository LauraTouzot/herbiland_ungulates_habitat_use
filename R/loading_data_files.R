### Loading csv data files
loading_data_files <- function(path, files_pattern = NULL, required_files = NULL, delimiters = NULL) {
  
  # checking that the specified path exists
  if (!dir.exists(path)) {
    stop(paste("Path", path, "doesn't exist"))
  }
  
  # defining patterns
  if (is.null(files_pattern)) {
    
    files_pattern <- list(camera_infos_raw = "camera_infos.*\\.csv$",
                          camera_history_raw = "camera_history.*\\.csv$",
                          deepfaune_raw = "deepfaune.*\\.csv$")
  }
  
  # defining delimiters
  if (is.null(delimiters)) {
    
    delimiters <- list(camera_infos_raw = ";",
                       camera_history_raw = ";",
                       deepfaune_raw = ",")
  }
  
  # creating storage list
  load_files <- list()
  
  # loading files
  for (file_names in names(files_pattern)) {
    
    # finding files matching the specified patterns
    data_files <- list.files(path, 
                             pattern = files_pattern[[file_names]], 
                             full.names = TRUE)
    
    if (length(data_files) == 0) {
      
      if (!is.null(required_files) && file_names %in% required_files) {
        stop(paste("Required file", file_names, "not found in", path))
      }
      
      warning(paste("No file found for", file_names, "in", path, "- skipped"))
      next  
    }
    
    # ensuring there is a no double files
    if (length(data_files) > 1) {
      warning(paste(
        "Several files found for", file_names, 
        "- use of the first one:", data_files[1]
      ))
    }
    
    delim <- delimiters[[file_names]]
    if (is.null(delim)) delim <- ","
    
    load_files[[file_names]] <- readr::read_delim(data_files[1], delim = delim, show_col_types = FALSE)
  }
  
  return(load_files)
}


### Finding and loading RData data files
find_file <- function(path, pattern) {
  
  file <- list.files(path, pattern = pattern, full.names = TRUE)[1]
  if (is.na(file)) stop("Aucun fichier trouvé pour le pattern : ", pattern,
                        " dans ", path)
  file
}


load_rdata <- function(file, object_name = NULL) {
  
  env <- new.env()
  load(file, envir = env)
  
  obj <- if (is.null(object_name)) ls(env)[1] else object_name
  if (!obj %in% ls(env)) stop("Objet '", obj, "' absent du fichier ", file)
  
  get(obj, envir = env)
}
