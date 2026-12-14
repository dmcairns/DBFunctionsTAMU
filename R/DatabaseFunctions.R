require(DBI)
require(dbplyr)

##### Database Connection ----

#' Open a DB Connection
#'
#' @param oldServer Logical to flag if using the old server
#' @return Database Connection
#' @export
createDBConnection <- function(oldServer=FALSE){
  if (oldServer == TRUE){
    hostIP <- '128.194.19.22'
  } else {
    theHost <- Sys.info()[["nodename"]]
    if(theHost == "geog-shiny.artsci.tamu.edu") {
      hostIP <- '127.0.0.1'
    } else {
      hostIP <- '10.55.182.125'
    }
  }

  DBI::dbConnect(RMySQL::MySQL(),
                    dbname = 'DH_Admin_Data',
                    host = hostIP,
                    user = Sys.getenv("DB_USER"),
                    password = Sys.getenv("DB_PASSWORD"))
}

#' Open a DB Connection to ABPA servers
#'
#' @param db_server Name of the server
#' @param db_name Name of the DB
#' @param requirePW Logical value to flag if password is required.
#' @return Database Connection
#' @export
createDBConnection_abpa <- function(db_server, db_name=NULL, requirePW=TRUE){
  if(requirePW){
    #my_pass <- rstudioapi::askForPassword("Enter your TAMU Password")
    my_pass <- keyring::key_get(service = "abpa", username = "cairns")

    if (is.null(my_pass) || nchar(my_pass) == 0) {
      stop("Password entry was canceled or empty.")
    }

    # Determine driver path based on Mac architecture
    freetds_path <- if (file.exists("/opt/homebrew/lib/libtdsodbc.so")) {
      "/opt/homebrew/lib/libtdsodbc.so"  # Apple Silicon
    } else {
      "/usr/local/lib/libtdsodbc.so"     # Intel Mac
    }
    if(!is.null(db_name)){
      con <- DBI::dbConnect(
        odbc::odbc(),
        Driver      = freetds_path,
        Server      = db_server,
        Database    = db_name,
        Port        = 1433,
        UID         = "AUTH\\cairns",      # Note double backslash
        PWD         = my_pass,
        TDS_Version = "7.4"
      )
    } else {
      con <- DBI::dbConnect(
        odbc::odbc(),
        Driver      = freetds_path,
        Server      = db_server,
        Database    = db_name,
        Port        = 1433,
        UID         = "AUTH\\cairns",      # Note double backslash
        PWD         = my_pass,
        TDS_Version = "7.4"
      )
    }
    return(con)
  } else {
    cat("Code not written for stored passwords\n")
  }
}


#' Open a DB Connection to a Microsoft Fabric SQL endpoint
#'
#' Uses fabricQueryR::fabric_sql_connect(). With requirePW = TRUE the user signs
#' in interactively through Microsoft Entra ID (browser). With requirePW = FALSE
#' the connection signs in as a service principal, reading the client secret
#' from the FABRIC_CLIENT_SECRET environment variable. Tenant and client IDs come
#' from FABRICQUERYR_TENANT_ID and FABRICQUERYR_CLIENT_ID.
#'
#' @param db_server Fabric SQL server name, a complete connection string copied
#'   from the Fabric portal, or a Warehouse/Lakehouse object returned by a
#'   fabricQueryR discovery function. Defaults to the TAMU Fabric SQL endpoint.
#' @param db_name Name of the database. Defaults to "ABPA Warehouse".
#' @param requirePW Logical value to flag interactive sign-in (TRUE) versus
#'   service principal sign-in with a client secret (FALSE)
#' @return Database Connection
#' @export
createDBConnection_fabric <- function(db_server="4oa7g2g2i24uposxn4zcxdynue-7skxvwjpbhwehbqgawlswfl7m4.datawarehouse.fabric.microsoft.com", db_name="ABPA Warehouse", requirePW=TRUE){
  if(requirePW){
    con <- fabricQueryR::fabric_sql_connect(
      server   = db_server,
      database = db_name
    )
  } else {
    client_secret <- Sys.getenv("FABRIC_CLIENT_SECRET")
    if (nchar(client_secret) == 0) {
      stop("FABRIC_CLIENT_SECRET is not set.")
    }
    con <- fabricQueryR::fabric_sql_connect(
      server    = db_server,
      database  = db_name,
      auth_args = list(password = client_secret, auth_type = "client_credentials")
    )
  }
  return(con)
}

#' Open a DB Connection to Helio Redshift server
#'
#' @param db_server Name of the server
#' @param db_name Name of the DB
#' @param requirePW Logical value to flag if password is required.
#' @return Database Connection
#' @export
createDBConnection_redshift <- function(db_server="tamu-usv-rs-01.ckpwibmvkp9u.us-east-1.redshift.amazonaws.com",
                                        db_name="tamu", requirePW=TRUE){
  if(requirePW){
    #my_pass <- rstudioapi::askForPassword("Enter your TAMU Password")
    my_pass <- keyring::key_get(service = "abpa", username = "cairns")

    if (is.null(my_pass) || nchar(my_pass) == 0) {
      stop("Password entry was canceled or empty.")
    }
    con <- DBI::dbConnect(
      RPostgres::Redshift(),
      dbname = db_name,
      host = db_server,
      port = 5439,
      user = Sys.getenv("REDSHIFT_USER"),
      password = Sys.getenv("REDSHIFT_PASSWORD")
    )
    return(con)
  }
}


#' Close non-ABPA server connections
#'
#' @return Logical value for each closed connection
#' @export
closeAllDBConnections <- function(){
  my_driver <- DBI::dbDriver("MySQL")
  all_connections <- DBI::dbListConnections(my_driver)
  lapply(all_connections, DBI::dbDisconnect)
}

#' Close ABPA server connections
#'
#' @return Logical value for each closed connection
#' @export
closeAllDBConnections_abpa <- function(){

  # Find all objects in the global environment that match the 'DBIConnection' class
  all_objects <- mget(ls(envir = .GlobalEnv), envir = .GlobalEnv)
  open_conns <- all_objects[sapply(all_objects, function(x) inherits(x, "DBIConnection"))]

  # Close the active connection objects
  lapply(open_conns, DBI::dbDisconnect)
}


#' Close Microsoft Fabric connections
#'
#' Finds valid DBI connections in the global environment that were opened
#' through the Microsoft ODBC driver (as createDBConnection_fabric() and
#' fabricQueryR::fabric_sql_connect() do) and disconnects them. ABPA (FreeTDS)
#' and other connections are left open.
#'
#' @return Number of connections closed (invisibly)
#' @export
closeAllDBConnections_fabric <- function(){
  is_fabric_conn <- function(x) {
    inherits(x, "DBIConnection") &&
      tryCatch(
        identical(x@info$dbms.name, "Microsoft SQL Server") &&
          grepl("msodbcsql", x@info$drivername, fixed = TRUE) &&
          DBI::dbIsValid(x),
        error = function(e) FALSE
      )
  }

  all_objects <- mget(ls(envir = .GlobalEnv), envir = .GlobalEnv)
  fabric_conns <- all_objects[vapply(all_objects, is_fabric_conn, logical(1))]

  invisible(vapply(fabric_conns, function(x) {
    DBI::dbDisconnect(x)
    TRUE
  }, logical(1)) |> sum())
}

#' Upsert entries into maria DB
#'
#' @param conn Database connection
#' @param local_df Data frame for local data
#' @param target_table Target table to add data to
#' @param unique_keys Unique keys
#'
#' @export
upsert_mariadb <- function(conn, local_df, target_table, unique_keys) {
  # 0. Early return if input dataframe is empty
  if (nrow(local_df) == 0) {
    message("Input data frame is empty. No operations performed.")
    return(0)
  }

  # Strip R row names attribute so DBI doesn't create extra columns
  rownames(local_df) <- NULL

  # 1. Generate a unique name for the temporary staging table
  staging_table <- paste0("tmp_staging_", as.integer(Sys.time()), "_", sample(1000:9999, 1))

  # Ensure the staging table is dropped even if the function errors out early
  on.exit({
    try(DBI::dbExecute(conn, sprintf("DROP TABLE IF EXISTS `%s`;", staging_table)), silent = TRUE)
  }, add = TRUE)

  # 2. Upload local data frame to temporary table
  message("Uploading local data to a temporary staging table...")
  DBI::dbWriteTable(conn, name = staging_table, value = local_df,
                    overwrite = TRUE, temporary = TRUE, row.names = FALSE)

  # 3. Build dynamic column strings and join conditions
  all_cols <- colnames(local_df)
  escaped_all_cols <- paste0('`', all_cols, '`', collapse = ", ")
  escaped_staging_cols <- paste0('s.`', all_cols, '`', collapse = ", ")

  # Create key match conditions for WHERE NOT EXISTS (e.g., t.`col1` <=> s.`col1` AND t.`col2` <=> s.`col2`)
  # Note: Uses NULL-safe equality operator (<=>) so NULL values match correctly
  join_conditions <- paste0(
    't.`', unique_keys, '` <=> s.`', unique_keys, '`',
    collapse = " AND "
  )

  # 4. Construct SQL to INSERT only rows where matching unique_keys don't already exist
  # row_names in target_table will automatically populate via default/auto_increment
  upsert_sql <- sprintf("
    INSERT INTO `%s` (%s)
    SELECT %s
    FROM `%s` s
    WHERE NOT EXISTS (
      SELECT 1
      FROM `%s` t
      WHERE %s
    );
  ", target_table, escaped_all_cols, escaped_staging_cols, staging_table, target_table, join_conditions)

  # 5. Execute query
  message("Executing remote database insert for new records...")
  rows_affected <- DBI::dbExecute(conn, upsert_sql)

  message(sprintf("Success! Processed %d local rows (%d new rows inserted) into '%s'.",
                  nrow(local_df), rows_affected, target_table))
  return(rows_affected)
}

#' Checks if Unique Keys exist
#'
#' @param inTable Name of DB table
#' @param oldServer Logical value to flag old server
#'
#' @export
checkForUniqueKeys <- function(inTable, oldServer=FALSE){
  # This function checks for the existence of unique keys in a database table
  dbConn <- DBFunctionsTAMU::createDBConnection(oldServer=FALSE)
  t.results <- DBI::dbGetQuery(dbConn, "SELECT TABLE_NAME, COLUMN_NAME, CONSTRAINT_NAME, REFERENCED_TABLE_NAME
                                        FROM INFORMATION_SCHEMA.KEY_COLUMN_USAGE
                                        WHERE TABLE_SCHEMA = 'DH_Admin_Data'")
  DBFunctionsTAMU::closeAllDBConnections()
  if(nrow(t.results)>0){
    keys <- t.results %>%
      dplyr::filter(TABLE_NAME==inTable) %>%
      pull(COLUMN_NAME)
  }
  if (length(keys>0)) return(keys) else return(NULL)
}

#####


