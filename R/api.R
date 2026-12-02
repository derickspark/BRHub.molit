# MOLIT 건축HUB 건축물대장정보 서비스 (BldRgstHubService) 클라이언트.
# 공공데이터포털 명세 (data.go.kr/data/15134735) 기준 10개 오퍼레이션.

.BASE_URL <- "https://apis.data.go.kr/1613000/BldRgstHubService"

# 한 번에 받을 수 있는 최대 행 수 (서버가 100 으로 제한한다).
.PAGE_SIZE <- 100L

.TYPES <- list(
  title       = list(op = "getBrTitleInfo",           label = "표제부"),
  recap_title = list(op = "getBrRecapTitleInfo",      label = "총괄표제부"),
  basis       = list(op = "getBrBasisOulnInfo",       label = "기본개요"),
  floor       = list(op = "getBrFlrOulnInfo",         label = "층별개요"),
  atch_jibun  = list(op = "getBrAtchJibunInfo",       label = "부속지번"),
  expos_area  = list(op = "getBrExposPubuseAreaInfo", label = "전유공용면적"),
  wclf        = list(op = "getBrWclfInfo",            label = "오수정화시설"),
  hsprc       = list(op = "getBrHsprcInfo",           label = "주택가격"),
  expos       = list(op = "getBrExposInfo",           label = "전유부"),
  jijigu      = list(op = "getBrJijiguInfo",          label = "지역지구구역")
)

#' 조회 가능한 건축물대장 종류
#'
#' @return `tibble` — `type` ([brhub_get()] 의 `type` 인자), `label` (한글명),
#'   `operation` (API 오퍼레이션), `fn` (바로가기 함수).
#'
#' @examples
#' brhub_types()
#'
#' @export
brhub_types <- function() {
  tibble::tibble(
    type      = names(.TYPES),
    label     = vapply(.TYPES, function(x) x$label, character(1L)),
    operation = vapply(.TYPES, function(x) x$op, character(1L)),
    fn        = paste0("brhub_", names(.TYPES), "()")
  )
}

.resolve_type <- function(type) {
  type <- as.character(type %||% "")
  if (length(type) != 1L || !type %in% names(.TYPES)) {
    stop(sprintf("알 수 없는 대장 종류: '%s'. 가능한 값: %s",
                 paste(type, collapse = ","),
                 paste(names(.TYPES), collapse = ", ")), call. = FALSE)
  }
  .TYPES[[type]]
}

.auth_hint <- function(code) {
  switch(
    as.character(code),
    "30" = , "20" = paste0(
      " — 공공데이터포털에서 `건축HUB_건축물대장정보 서비스` ",
      "활용신청이 승인됐는지, 키가 맞는지 확인하세요."),
    "22" = " — 일일 호출 한도를 초과했습니다.",
    "31" = " — 키 활용기간이 만료됐습니다.",
    "04" = " — 제공기관 서버 오류입니다. 잠시 후 다시 시도하세요.",
    ""
  )
}

# 잠깐 뒤 다시 하면 풀릴 수 있는 오류 (네트워크 끊김, 서버 일시 오류 등).
.stop_transient <- function(msg) {
  stop(structure(
    class = c("brhub_transient", "error", "condition"),
    list(message = msg, call = NULL)
  ))
}

.sleep <- function(secs) Sys.sleep(secs)

# fn() 을 실행하고, 일시적 오류면 잠깐 쉬었다가 다시 시도한다.
.with_retry <- function(fn, retries = 2L, waits = c(2, 5, 10)) {
  retries <- suppressWarnings(as.integer(retries %||% 0L))
  if (is.na(retries) || retries < 0L) retries <- 0L
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    out <- tryCatch(fn(), brhub_transient = function(e) e)
    if (!inherits(out, "brhub_transient")) return(out)
    if (attempt > retries) {
      msg <- conditionMessage(out)
      if (retries > 0L) {
        msg <- sprintf("%s (%d회 재시도 후에도 실패)", msg, retries)
      }
      stop(msg, call. = FALSE)
    }
    .sleep(waits[min(attempt, length(waits))])
  }
}

.body_snippet <- function(body, n = 120L) {
  if (length(body) == 0L) return("")
  txt <- tryCatch(rawToChar(body[seq_len(min(length(body), 600L))]),
                  error = function(e) "")
  txt <- iconv(txt, "UTF-8", "UTF-8", sub = "")
  if (is.na(txt)) return("")
  txt <- gsub("<[^>]*>", " ", txt)
  txt <- trimws(gsub("[[:space:]]+", " ", txt))
  substr(txt, 1L, n)
}

# 한 페이지 호출 (일시적 오류는 재시도) → list(rows, total)
.fetch_page <- function(op, query, service_key, page, timeout = 30L,
                        retries = getOption("BRHub.molit.retries", 2L)) {
  .with_retry(
    function() .fetch_page_once(op, query, service_key, page, timeout),
    retries = retries
  )
}

.fetch_page_once <- function(op, query, service_key, page, timeout = 30L) {
  req <- httr2::request(paste0(.BASE_URL, "/", op))
  req <- do.call(httr2::req_url_query, c(
    list(req, serviceKey = service_key),
    query,
    list(pageNo = as.character(page), numOfRows = as.character(.PAGE_SIZE))
  ))
  req <- httr2::req_user_agent(req, "R-BRHub.molit/0.2.1")
  req <- httr2::req_timeout(req, as.numeric(timeout))
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  # 인터넷 끊김·DNS 실패·타임아웃은 요청 자체가 실패한다.
  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      detail <- conditionMessage(e)
      if (!is.null(e$parent)) detail <- conditionMessage(e$parent)
      detail <- trimws(gsub("[[:space:]]+", " ", detail))
      .stop_transient(sprintf(
        "네트워크 오류 \u2014 인터넷/DNS 연결을 확인하세요: %s", detail))
    }
  )
  status <- httr2::resp_status(resp)
  body <- if (httr2::resp_has_body(resp)) {
    httr2::resp_body_raw(resp)
  } else {
    raw(0)
  }
  # 인증 오류는 HTTP 4xx + XML 본문으로 오므로 본문을 먼저 읽는다.
  doc <- tryCatch(
    if (length(body) > 0L) xml2::read_xml(body) else NULL,
    error = function(e) NULL
  )
  if (is.null(doc)) {
    # XML 이 아닌 응답: 관문의 차단·과부하(503)·점검 화면 등.
    snip <- .body_snippet(body)
    .stop_transient(sprintf(
      "HTTP %d%s \u2014 서버가 XML 이 아닌 응답을 보냈습니다 (일시적 과부하·점검일 수 있음).",
      status, if (nzchar(snip)) sprintf(" [%s]", snip) else ""))
  }

  rr <- xml2::xml_text(
    xml2::xml_find_first(doc, ".//cmmMsgHeader/returnReasonCode"))
  if (!is.na(rr) && nzchar(rr) && !(rr %in% c("00", "0", "000"))) {
    err <- xml2::xml_text(xml2::xml_find_first(doc, ".//cmmMsgHeader/errMsg"))
    auth <- xml2::xml_text(
      xml2::xml_find_first(doc, ".//cmmMsgHeader/returnAuthMsg"))
    msg <- sprintf("건축HUB API 오류 (HTTP %d, 코드=%s): %s / %s%s",
                   status, rr,
                   if (is.na(err)) "" else err,
                   if (is.na(auth)) "" else auth,
                   .auth_hint(rr))
    if (rr %in% c("01", "1", "04", "4", "05", "5")) .stop_transient(msg)
    stop(msg, call. = FALSE)
  }
  if (status %in% c(429L, 500L, 502L, 503L, 504L)) {
    .stop_transient(sprintf("HTTP %d", status))
  }
  if (status >= 400L) stop(sprintf("HTTP %d", status), call. = FALSE)

  rc <- xml2::xml_text(xml2::xml_find_first(doc, ".//resultCode"))
  if (!is.na(rc) && nzchar(rc) && !(rc %in% c("00", "0", "000"))) {
    rm <- xml2::xml_text(xml2::xml_find_first(doc, ".//resultMsg"))
    stop(sprintf("건축HUB API 오류 (코드=%s): %s",
                 rc, if (is.na(rm)) "" else rm), call. = FALSE)
  }

  items <- xml2::xml_find_all(doc, ".//items/item")
  rows <- lapply(items, function(it) {
    kids <- xml2::xml_children(it)
    vals <- trimws(xml2::xml_text(kids))
    names(vals) <- xml2::xml_name(kids)
    vals
  })
  total <- suppressWarnings(as.integer(
    xml2::xml_text(xml2::xml_find_first(doc, ".//totalCount"))))
  if (is.na(total)) total <- length(rows)
  list(rows = rows, total = total)
}

# 모든 페이지 순회 → tibble
.fetch_all <- function(type, query, service_key, max_rows = 10000,
                       timeout = 30L, verbose = TRUE) {
  info <- .resolve_type(type)
  max_rows <- suppressWarnings(as.numeric(max_rows %||% Inf))
  if (length(max_rows) != 1L || is.na(max_rows) || max_rows <= 0) {
    max_rows <- Inf
  }

  first <- .fetch_page(info$op, query, service_key, 1L, timeout)
  total <- first$total
  rows <- first$rows
  target <- min(total, max_rows)
  n_pages <- if (target > 0) as.integer(ceiling(target / .PAGE_SIZE)) else 1L

  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf(
      "%s: 전체 %s건 · %d회 호출 (회당 %d건)",
      info$label, format(total, big.mark = ","), n_pages, .PAGE_SIZE))
  }

  if (n_pages > 1L) {
    pb <- NULL
    if (isTRUE(verbose)) {
      pb <- cli::cli_progress_bar(
        name = sprintf("%s 다운로드", info$label),
        total = n_pages, clear = FALSE, .auto_close = FALSE)
      cli::cli_progress_update(id = pb, set = 1L)
    }
    for (page in seq.int(2L, n_pages)) {
      res <- .fetch_page(info$op, query, service_key, page, timeout)
      if (length(res$rows) == 0L) break
      rows <- c(rows, res$rows)
      if (!is.null(pb)) cli::cli_progress_update(id = pb, set = page)
    }
    if (!is.null(pb)) cli::cli_progress_done(id = pb)
  }

  truncated <- total > max_rows
  if (truncated) {
    if (length(rows) > max_rows) rows <- rows[seq_len(max_rows)]
    warning(sprintf(paste0(
      "전체 %s건 중 %s건만 받았습니다 (max_rows = %s). ",
      "전부 받으려면 max_rows = Inf 로 지정하세요 (약 %d회 호출)."),
      format(total, big.mark = ","), format(length(rows), big.mark = ","),
      format(max_rows, big.mark = ","),
      as.integer(ceiling(total / .PAGE_SIZE))), call. = FALSE)
  }

  out <- .rows_to_tibble(rows)
  attr(out, "total_count") <- total
  attr(out, "type") <- type
  if (isTRUE(verbose)) {
    cli::cli_alert_success(sprintf("%s %s건 수신", info$label,
                                   format(nrow(out), big.mark = ",")))
  }
  out
}
