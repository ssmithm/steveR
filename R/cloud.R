#' Return an existing environment variable value
#'
#' @param vars Character vector of environment variable names.
#'
#' @return Character vector of non-empty environment variable values.
#'
#' @keywords internal
#' @noRd
env_paths <- function(vars) {
  paths <- Sys.getenv(vars, unset = "")
  paths[nzchar(paths)]
}


#' Safely list immediate subdirectories
#'
#' @param path Directory path.
#'
#' @return Character vector of immediate subdirectories.
#'
#' @keywords internal
#' @noRd
list_dirs_safe <- function(path) {
  if (!dir.exists(path)) {
    return(character())
  }

  list.dirs(path, full.names = TRUE, recursive = FALSE)
}


#' Find a cloud storage root folder
#'
#' @param candidates Character vector of candidate directory paths.
#' @param provider Name of the cloud storage provider, used in error messages.
#'
#' @return A character string giving the first detected cloud storage root.
#'
#' @keywords internal
#' @noRd
cloud_root <- function(candidates, provider = "cloud storage") {
  candidates <- candidates[nzchar(candidates)]
  candidates <- normalizePath(candidates, winslash = "/", mustWork = FALSE)
  candidates <- unique(candidates)
  candidates <- candidates[dir.exists(candidates)]

  if (length(candidates) == 0) {
    stop(
      "Could not find ", provider, " folder. ",
      "Set the appropriate path in ~/.Renviron.",
      call. = FALSE
    )
  }

  candidates[[1]]
}


#' Build a path relative to a cloud storage root
#'
#' @param root Cloud storage root path.
#' @param ... Path components inside the cloud storage folder.
#' @param must_exist Logical. If `TRUE`, checks whether the resulting path
#'   exists and throws an error if it does not.
#'
#' @return A character string giving the full path.
#'
#' @keywords internal
#' @noRd
cloud_path <- function(root, ..., must_exist = FALSE) {
  path <- file.path(root, ...)

  if (must_exist && !file.exists(path)) {
    stop("File does not exist: ", path, call. = FALSE)
  }

  path
}

#' Locate the Dropbox root folder
#'
#' `dropbox_root()` searches for the user's Dropbox folder across common Dropbox
#' installation locations on macOS and Windows.
#'
#' The function first checks the `DROPBOX_PATH` environment variable. If that
#' variable is set and points to an existing directory, it is used as the Dropbox
#' root. Otherwise, the function searches common Dropbox locations.
#'
#' @return A character string giving the path to the detected Dropbox root.
#'
#' @examples
#' \dontrun{
#' dropbox_root()
#' }
#'
#' @export
dropbox_root <- function() {
  home <- path.expand("~")
  userprofile <- Sys.getenv("USERPROFILE", unset = "")

  cloud_storage <- file.path(home, "Library", "CloudStorage")
  cloud_dirs <- list_dirs_safe(cloud_storage)
  dropbox_cloud_dirs <- cloud_dirs[
    grepl("Dropbox", basename(cloud_dirs), ignore.case = TRUE)
  ]

  candidates <- c(
    env_paths("DROPBOX_PATH"),

    # macOS and general
    file.path(home, "Dropbox"),
    file.path(home, "UF Dropbox"),
    file.path(home, "Library", "CloudStorage", "Dropbox"),
    file.path(home, "Library", "CloudStorage", "UF Dropbox"),
    dropbox_cloud_dirs,

    # Windows
    file.path(userprofile, "Dropbox"),
    file.path(userprofile, "UF Dropbox")
  )

  cloud_root(candidates, provider = "Dropbox")
}


#' Build a file path relative to Dropbox
#'
#' @param ... Path components inside Dropbox.
#' @param must_exist Logical. If `TRUE`, checks whether the path exists.
#'
#' @return A character string giving the full path.
#'
#' @examples
#' \dontrun{
#' dropbox_path("Projects", "my_project", "data.csv")
#' }
#'
#' @export
dropbox_path <- function(..., must_exist = FALSE) {
  cloud_path(dropbox_root(), ..., must_exist = must_exist)
}

#' Locate the Google Drive root folder
#'
#' `google_drive_root()` searches for the user's local Google Drive folder across
#' common macOS and Windows locations.
#'
#' The function first checks `GOOGLE_DRIVE_PATH`. If set, that path is used.
#'
#' @return A character string giving the path to the detected Google Drive root.
#'
#' @examples
#' \dontrun{
#' google_drive_root()
#' }
#'
#' @export
google_drive_root <- function() {
  home <- path.expand("~")
  userprofile <- Sys.getenv("USERPROFILE", unset = "")

  cloud_storage <- file.path(home, "Library", "CloudStorage")
  cloud_dirs <- list_dirs_safe(cloud_storage)
  google_cloud_dirs <- cloud_dirs[
    grepl("^GoogleDrive", basename(cloud_dirs), ignore.case = TRUE)
  ]

  user_dirs <- c(
    list_dirs_safe(home),
    list_dirs_safe(userprofile)
  )

  google_user_dirs <- user_dirs[
    grepl("Google Drive|GoogleDrive", basename(user_dirs), ignore.case = TRUE)
  ]

  candidates <- c(
    env_paths("GOOGLE_DRIVE_PATH"),

    # macOS older and newer patterns
    file.path(home, "Google Drive"),
    file.path(home, "My Drive"),
    google_cloud_dirs,
    file.path(google_cloud_dirs, "My Drive"),

    # Windows/common user folders
    file.path(userprofile, "Google Drive"),
    file.path(userprofile, "My Drive"),
    google_user_dirs,
    file.path(google_user_dirs, "My Drive")
  )

  cloud_root(candidates, provider = "Google Drive")
}


#' Build a file path relative to Google Drive
#'
#' @param ... Path components inside Google Drive.
#' @param must_exist Logical. If `TRUE`, checks whether the path exists.
#'
#' @return A character string giving the full path.
#'
#' @examples
#' \dontrun{
#' google_drive_path("Projects", "my_project", "data.csv")
#' }
#'
#' @export
google_drive_path <- function(..., must_exist = FALSE) {
  cloud_path(google_drive_root(), ..., must_exist = must_exist)
}

#' Locate the OneDrive root folder
#'
#' `onedrive_root()` searches for the user's local OneDrive folder across common
#' macOS and Windows locations.
#'
#' The function first checks `ONEDRIVE_PATH`, followed by common Windows
#' OneDrive environment variables.
#'
#' @return A character string giving the path to the detected OneDrive root.
#'
#' @examples
#' \dontrun{
#' onedrive_root()
#' }
#'
#' @export
onedrive_root <- function() {
  home <- path.expand("~")
  userprofile <- Sys.getenv("USERPROFILE", unset = "")

  home_dirs <- list_dirs_safe(home)
  userprofile_dirs <- list_dirs_safe(userprofile)

  home_onedrive_dirs <- c(home_dirs, userprofile_dirs)
  home_onedrive_dirs <- home_onedrive_dirs[
    grepl("^OneDrive", basename(home_onedrive_dirs), ignore.case = TRUE)
  ]

  cloud_storage <- file.path(home, "Library", "CloudStorage")
  cloud_dirs <- list_dirs_safe(cloud_storage)
  cloud_onedrive_dirs <- cloud_dirs[
    grepl("^OneDrive", basename(cloud_dirs), ignore.case = TRUE)
  ]

  candidates <- c(
    env_paths(c(
      "ONEDRIVE_PATH",
      "OneDrive",
      "OneDriveCommercial",
      "OneDriveConsumer"
    )),

    # Common locations
    file.path(home, "OneDrive"),
    file.path(userprofile, "OneDrive"),

    # Account-specific folders, e.g. OneDrive - University of Florida
    home_onedrive_dirs,
    cloud_onedrive_dirs
  )

  cloud_root(candidates, provider = "OneDrive")
}


#' Build a file path relative to OneDrive
#'
#' @param ... Path components inside OneDrive.
#' @param must_exist Logical. If `TRUE`, checks whether the path exists.
#'
#' @return A character string giving the full path.
#'
#' @examples
#' \dontrun{
#' onedrive_path("Projects", "my_project", "data.csv")
#' }
#'
#' @export
onedrive_path <- function(..., must_exist = FALSE) {
  cloud_path(onedrive_root(), ..., must_exist = must_exist)
}

#' Locate the iCloud Drive root folder
#'
#' `icloud_root()` searches for the user's local iCloud Drive folder across
#' common macOS and Windows locations.
#'
#' The function first checks `ICLOUD_PATH`. If set, that path is used.
#'
#' @return A character string giving the path to the detected iCloud Drive root.
#'
#' @examples
#' \dontrun{
#' icloud_root()
#' }
#'
#' @export
icloud_root <- function() {
  home <- path.expand("~")
  userprofile <- Sys.getenv("USERPROFILE", unset = "")

  candidates <- c(
    env_paths("ICLOUD_PATH"),

    # macOS
    file.path(
      home,
      "Library",
      "Mobile Documents",
      "com~apple~CloudDocs"
    ),

    # Possible Windows iCloud Drive locations
    file.path(userprofile, "iCloudDrive"),
    file.path(userprofile, "iCloud Drive"),
    file.path(userprofile, "Pictures", "iCloud Photos")
  )

  cloud_root(candidates, provider = "iCloud Drive")
}


#' Build a file path relative to iCloud Drive
#'
#' @param ... Path components inside iCloud Drive.
#' @param must_exist Logical. If `TRUE`, checks whether the path exists.
#'
#' @return A character string giving the full path.
#'
#' @examples
#' \dontrun{
#' icloud_path("Documents", "Projects", "file.csv")
#' }
#'
#' @export
icloud_path <- function(..., must_exist = FALSE) {
  cloud_path(icloud_root(), ..., must_exist = must_exist)
}
