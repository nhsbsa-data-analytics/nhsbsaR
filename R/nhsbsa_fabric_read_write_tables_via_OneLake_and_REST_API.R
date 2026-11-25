# Internal helpers
nhsbsa_fabric_auth_args <- function() {
  list(
    auth_type = "resource_owner",
    username  = Sys.getenv("FABRIC_USERNAME"),
    password  = Sys.getenv("FABRIC_PASSWORD")
  )
}

nhsbsa_fabric_find_lakehouse <- function(lakehouse, workspace = NULL, auth_args) {
  lakehouses <- fabricQueryR::fabric_catalog_search(
    search    = lakehouse, # narrow the fuzzy search for efficiency
    types     = "Lakehouse",
    auth_args = auth_args
  )

  lakehouses <- Filter(function(search_result) {
    (is.null(workspace) || identical(search_result$workspaceDisplayName, workspace)) &&
      identical(search_result$displayName, lakehouse)
  }, lakehouses)

  where <- if (is.null(workspace)) "" else paste0(" in workspace '", workspace, "'")

  if (length(lakehouses) == 0) {
    stop("No lakehouses found with the name '", lakehouse, "'", where, ".", call. = FALSE)
  }

  if (length(lakehouses) > 1) {
    found_ws <- vapply(lakehouses, function(lh) lh$workspaceDisplayName %||% NA_character_,
                       character(1))
    stop("Found ", length(lakehouses), " lakehouses with the name '", lakehouse, "'", where,
         " in workspaces:\n",
         paste0("  - ", found_ws, collapse = "\n"),
         "\nSpecify the workspace argument to choose one.", call. = FALSE)
  }

  lakehouses[[1]]
}

#' Read and write lakehouse tables via OneLake API / REST API
#'
#' @description
#' These functions utilise a combination of OneLake API and REST API to read lakehouse tables into local R data frames and write local R data frames into lakehouse tables.
#' A Spark session is NOT required.
#'
#' @details
#' You need the `FABRICQUERYR_TENANT_ID` environment variable set in `.Renviron`. This is an identifier of NHSBSA's corporate account with Fabric. Can be obtained from <https://app.fabric.microsoft.com> -> Profile icon -> Exclamation mark near Tenant Name.
#'
#' You also need `FABRIC_USERNAME` and `FABRIC_PASSWORD` environment variables, which are likely already in place for use in `con_nhsbsa_fabric()`.
#'
#' `nhsbsa_fabric_write_table()` depends on package \pkg{arrow} and uploads Parquet files to a staging area under `Files/`, then converts them to a Delta table and cleans up the staging area.
#'
#' `nhsbsa_fabric_read_table()` depends on package \pkg{nanoarrow} and a local Python environment.
#' Ensure `reticulate` is pointed at the appropriate Python instance, e.g.
#'
#' `Sys.setenv(RETICULATE_PYTHON = "C:/ProgramData/Anaconda3/python.exe")`
#'
#' ...and that the Python environment has the required dependencies:
#'
#' `system2("C:/ProgramData/Anaconda3/python.exe", c("-m", "pip", "install", "deltalake==1.6.2", "nanoarrow==0.8.0"))`
#'
#' Verify the above has worked: `fabricQueryR::fabric_delta_config(initialize = TRUE)`
#'
#' @return
#' `nhsbsa_fabric_read_table()` returns a tibble.
#'
#' @param workspace Character. Optional workspace name for when the lakehouse name is not unique.
#' @param lakehouse Character. Lakehouse name.
#' @param schema Character. Lakehouse schema. Specify explicitly (best practice) or omit to use lakehouse's default schema (most commonly `dbo`).
#' @param table Character. Table name.
#'
#' @examples
#' \dontrun{
#' nhsbsa_fabric_write_table(
#'   lakehouse = "dsaas_int999_xxx",
#'   schema = "dbo",
#'   table = "mtcars",
#'   data = mtcars
#'   )
#'
#' df <- nhsbsa_fabric_read_table(
#'   lakehouse = "dsaas_int999_xxx",
#'   schema = "dbo",
#'   table = "mtcars"
#'   )
#' }
#' @name nhsbsa_fabric_read_write_tables_via_OneLake_and_REST_API
#' @export
nhsbsa_fabric_read_table <- function(
    lakehouse,
    schema = NULL,
    table,
    workspace = NULL
    ) {

  auth_args <- nhsbsa_fabric_auth_args()

  lh <- nhsbsa_fabric_find_lakehouse(lakehouse, workspace, auth_args)

  fabricQueryR::fabric_lakehouse_read_table(
    lakehouse = lh,
    schema = schema,
    table = table,
    auth_args = auth_args
  )

}

#' @rdname nhsbsa_fabric_read_write_tables_via_OneLake_and_REST_API
#' @param data tibble or data.frame to be written to the lakehouse.
#' @param mode Character. `"Overwrite"` (default) or `"Append"`.
#' @export
nhsbsa_fabric_write_table <- function(
    lakehouse,
    schema = NULL,
    table,
    data,
    mode = "Overwrite",
    workspace = NULL
) {

  mode <- match.arg(mode, c("Overwrite", "Append"))

  auth_args <- nhsbsa_fabric_auth_args()

  lh <- nhsbsa_fabric_find_lakehouse(lakehouse, workspace, auth_args)

  res <- fabricQueryR::fabric_lakehouse_write_table(
    lakehouse = lh,
    schema = schema,
    table = table,
    data = data,
    mode = mode,
    auth_args = auth_args
  )

  if (!identical(res$operation_status$status, "Succeeded")) {
    stop("Write failed: ", format(res$operation_status$error), call. = F)
  }

  target <- if (is.null(schema)) table else paste(schema, table, sep = ".")
  action <- if (mode == "Overwrite") "(over)written" else "appended"
  rows   <- format(res$rows, big.mark = ",", scientific = F)

  cli::cli_alert_success("{target} {action} successfully: {rows} rows")

}
