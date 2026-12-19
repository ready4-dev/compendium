#' Get an object from the global environment or fall back to a locked RDS file
#' @param obj_nm_1L_chr Object name in `.GlobalEnv`.
#' @param rds_nm_1L_chr RDS filename inside `lock_dir_1L_chr`.
#' @param lock_dir_1L_chr Directory containing locked RDS files.
#' @return Loaded R object or `NULL` if absent.
get_cached_ls <- function(obj_nm_1L_chr, rds_nm_1L_chr, lock_dir_1L_chr) {
  if (exists(obj_nm_1L_chr, envir = .GlobalEnv) && !is.null(get(obj_nm_1L_chr, envir = .GlobalEnv))) {
    get(obj_nm_1L_chr, envir = .GlobalEnv)
  } else {
    p_1L <- file.path(lock_dir_1L_chr, rds_nm_1L_chr)
    if (file.exists(p_1L)) readRDS(p_1L) else NULL
  }
}
