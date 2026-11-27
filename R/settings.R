#' Set or get the public-data-portal service key
#'
#' Stores the service key in the `BRHUB_MOLIT_KEY` environment variable for
#' the current R session. Either the URL-encoded or the decoded form of the
#' key works. The key must be approved for
#' "국토교통부_건축HUB_건축물대장정보 서비스" on <https://www.data.go.kr>.
#'
#' If `BRHUB_MOLIT_KEY` is not set, [brhub_get_key()] falls back to
#' `RTDOWN_MOLIT_KEY` (the same portal key used by the `rtdown.molit`
#' package). To persist the key, add `BRHUB_MOLIT_KEY=...` to `~/.Renviron`.
#'
#' @param key Character. 공공데이터포털 인증키 (Encoding 또는 Decoding 형식).
#'
#' @return Invisibly returns the key (the getter returns `""` when unset).
#'
#' @examples
#' \dontrun{
#' brhub_set_key("xxxxxxxx...")
#' brhub_get_key()
#' }
#'
#' @export
brhub_set_key <- function(key) {
  if (is.null(key) || !is.character(key) ||
      length(key) != 1L || !nzchar(key)) {
    stop("`key` 는 비어있지 않은 문자열이어야 합니다.", call. = FALSE)
  }
  Sys.setenv(BRHUB_MOLIT_KEY = key)
  invisible(key)
}

#' @rdname brhub_set_key
#' @export
brhub_get_key <- function() {
  v <- Sys.getenv("BRHUB_MOLIT_KEY", unset = "")
  if (!nzchar(v)) v <- Sys.getenv("RTDOWN_MOLIT_KEY", unset = "")
  v
}
