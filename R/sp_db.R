#' Create a connection to a SharePoint site as a local duckdb database
sp_db_connect <- function(
  ...,
  sp_site = NULL,
  drv = duckdb::duckdb(),
  ext = "duckdb",
  dbdir = NULL,
  read_only = FALSE
) {
  sp_site <- sp_site %||% sharepointr::get_sp_site(...)

  if (is.null(dbdir)) {
    dbdir <- fs::path_sanitize(
      fs::path(sp_site[["properties"]][["name"]], ext = ext)
    )
  }

  DBI::dbConnect(
    drv = drv,
    dbdir = dbdir,
    read_only = read_only
  )
}

#' Create a table in a connection
sp_db_create_table <- function(
  sp_list,
  conn,
  name = NULL,
  fields = NULL,
  ...
) {
  DBI::dbCreateTable(
    conn,
    name = name %||% sp_list[["properties"]][["name"]],
    fields = fields %||%
      DBI::dbDataType(
        conn,
        # TODO: Use the top OData parameter to get just the first item
        obj = sp_db_list_items(
          sp_list = sp_list,
          ...
        )[1, ]
      )
  )
}

#' Write a table to a connection
sp_db_write_table <- function(
  sp_list,
  conn,
  name = NULL,
  value = NULL,
  ...,
  col_select = "editable",
  overwrite = FALSE
) {
  value <- value %||%
    sp_db_list_items(
      sp_list = sp_list,
      ...,
      col_select = col_select
    )

  if (is.null(value)) {
    return(conn)
  }

  DBI::dbWriteTable(
    conn = conn,
    name = name %||% sp_list[["properties"]][["name"]],
    value = value,
    overwrite = overwrite
  )
}

#' Create tables in a connection based on lists from a site
sp_db_create_tables <- function(
  sp_site = NULL,
  conn = NULL,
  ...,
  drop_hidden = TRUE
) {
  if (is.character(sp_site) && is.null(conn)) {
    sp_site <- sharepointr::get_sp_site(sp_site)
  }

  conn <- conn %||%
    sp_db_connect(
      sp_site = sp_site
    )

  sp_site_tables <- sp_db_list_sp_lists(
    sp_site = sp_site,
    drop_hidden = drop_hidden,
    ...
  )

  map(
    sp_site_tables,
    \(i) {
      sp_db_create_table(
        conn = conn,
        sp_list = i
      )
    }
  )

  conn
}

#' Write lists from a site to tables in a connection
sp_db_write_tables <- function(
  sp_site = NULL,
  conn = NULL,
  ...,
  drop_hidden = TRUE,
  overwrite = TRUE
) {
  if (is.character(sp_site) && is.null(conn)) {
    sp_site <- sharepointr::get_sp_site(sp_site)
  }

  conn <- conn %||%
    sp_db_connect(
      sp_site = sp_site
    )

  sp_site_tables <- sp_db_list_sp_lists(
    sp_site = sp_site,
    drop_hidden = drop_hidden,
    ...
  )

  map(
    sp_site_tables,
    \(i) {
      sp_db_write_table(
        conn = conn,
        sp_list = i
      )
    }
  )

  conn
}

#' Wrapper for `sharepointr::list_sp_lists`
#' @noRd
sp_db_list_sp_lists <- function(
  sp_site = NULL,
  ...,
  drop_hidden = TRUE
) {
  sp_site_lists <- sharepointr::list_sp_lists(
    site = sp_site,
    ...,
    as_data_frame = FALSE
  )

  # TODO: Add this as a feature to `sharepointr::list_sp_lists`
  if (drop_hidden) {
    sp_site_lists <- discard(
      sp_site_lists,
      \(x) {
        x[["properties"]][["list"]][["hidden"]]
      }
    )
  }

  list_names <- map(
    sp_site_lists,
    \(x) {
      x[["properties"]][["name"]]
    }
  )

  set_names(
    sp_site_lists,
    list_names
  )
}

#' Wrapper for `sharepointr::list_sp_list_items`
#' @noRd
sp_db_list_items <- function(
  sp_list,
  ...,
  col_select = "editable",
  overwrite = FALSE
) {
  sharepointr::list_sp_list_items(
    sp_list = sp_list,
    ...,
    col_select = col_select,
    overwrite = overwrite
  )
}
