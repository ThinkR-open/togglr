#' @title create_client
#' @description  create a client
#'
#' @param name client name
#' @param workspace_id workspace id
#' @param api_token the toggl api token
#'
#' @return the created client, as returned by the API (a list with its `id`)
#' @importFrom glue glue
#' @importFrom magrittr %>%
#' @importFrom jsonlite toJSON
#' @examples 
#' \dontrun{
#' get_toggl_api_token()# set your api token here
#' create_client("new client")
#' }
#' @export
create_client <- function(name = "wihtout client",
                          api_token = get_toggl_api_token(),
                          workspace_id = get_workspace_id(api_token)
                          ){

message(glue("we create the client : {name}"))
toggl_request("POST", glue::glue("https://api.track.toggl.com/api/v9/workspaces/{workspace_id}/clients"),
              api_token = api_token,
              body = toJSON(list(name = name, wid = workspace_id), auto_unbox = TRUE))$content
}


#' get_all_client_info
#'
#' @param api_token the toggl api token
#' @param workspace_id workspace_id
#'
#' @return a data.frame
#' @export
#' @examples 
#' \dontrun{
#' get_all_client_info()
#' }
#' @export
get_all_client_info <- function(api_token=get_toggl_api_token(),workspace_id = get_workspace_id(api_token) ){
  out <- toggl_GET(glue::glue("https://api.track.toggl.com/api/v9/workspaces/{workspace_id}/clients"),
                   api_token = api_token)$content %>% bind_rows()
  # workspace sans client : l'API renvoie null ou [], garder les colonnes id et name
  if (nrow(out) == 0) out <- dplyr::tibble(id = integer(0), name = character(0))
  out
}



#' client_name_to_id
#'
#' return client id from client name
#' @param name client name
#' @param api_token the toggl api token
#' @param workspace_id workspace id
#' @importFrom assertthat assert_that is.string
#' @importFrom dplyr filter pull
#' @return the client id. A client named exactly `name` wins; without one,
#'   the clients whose name differs only by case or surrounding spaces are
#'   returned, so that "ATIH" finds "atih" instead of creating a second client.
#' @export
#'
client_name_to_id <- function(name, api_token = get_toggl_api_token(),
                              workspace_id = get_workspace_id(api_token)) {
  assertthat::assert_that(is.string(name))
  clients <- get_all_client_info(api_token = api_token, workspace_id = workspace_id)
  exact <- clients$id[clients$name == name]
  if (length(exact) > 0) {
    return(exact)
  }
  clients$id[tolower(trimws(clients$name)) == tolower(trimws(name))]
}
#' client_id_to_name
#' 
#' return client name from client id
#'
#' @param id client id
#' @param api_token the toggl api token
#' @param workspace_id workspace id
#' @importFrom assertthat assert_that is.string
#' @importFrom dplyr filter pull
#' @return the client name
#' @export
#'
client_id_to_name <- function(id, api_token = get_toggl_api_token(),
                              workspace_id = get_workspace_id(api_token)) {
  get_all_client_info(api_token = api_token, workspace_id = workspace_id) %>%
    filter(id == !!id) %>%
    pull("name")
}


#' get_client_project
#'
#' @param id client id
#' @param api_token the toggl api token
#' @param workspace_id workspace_id
#' @importFrom assertthat assert_that is.string
#' @importFrom dplyr filter pull
#' @return the client name
#' @export
#'
get_client_project <- function(id,api_token=get_toggl_api_token(),workspace_id = get_workspace_id(api_token)){
  
  get_all_projects(api_token = api_token, workspace_id = workspace_id) %>%
    dplyr::filter(client_id == !! id)

}
