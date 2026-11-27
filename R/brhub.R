#' 건축물대장 조회
#'
#' 국토교통부 건축HUB 건축물대장정보 서비스에서 한 종류의 대장을 받아
#' `tibble` 로 돌려준다. 위치는 **주소 문자열**(`address`) 또는
#' **코드**(`sigungu_cd` + `bjdong_cd`, 필요하면 `bun` / `ji`) 로 지정한다.
#'
#' `brhub_title()` 등 10개 바로가기 함수는 `type` 만 고정한 것이다.
#' `brhub()` 는 인자가 빠져 있으면 메뉴로 종류와 주소를 묻는다.
#' 주소가 여러 개 담긴 데이터프레임은 [brhub_bind()] 를 쓴다
#' (`brhub(df)` 로도 된다).
#'
#' 서버는 한 번에 100건까지만 주므로 자동으로 페이지를 넘기며 받는다.
#' 번지 없이 동 전체를 받거나 대단지의 전유부·주택가격을 받으면 수만 건이
#' 될 수 있어, 기본으로 `max_rows = 10000` (100회 호출) 까지만 받고
#' 경고한다.
#'
#' @param type 대장 종류. [brhub_types()] 의 `type` 값 중 하나:
#'   `"title"` (표제부), `"recap_title"` (총괄표제부), `"basis"` (기본개요),
#'   `"floor"` (층별개요), `"atch_jibun"` (부속지번), `"expos_area"`
#'   (전유공용면적), `"wclf"` (오수정화시설), `"hsprc"` (주택가격),
#'   `"expos"` (전유부), `"jijigu"` (지역지구구역).
#' @param address 지번 주소. 예: `"서울 강남구 역삼동 736"`,
#'   `"강남구 역삼동 736-1"`, `"양평군 양평읍 양근리 산 12"`. 번지를 빼면
#'   (`"강남구 역삼동"`) 동 전체를 받는다. 도로명 주소는 지원하지 않는다.
#' @param sigungu_cd,bjdong_cd `address` 대신 쓰는 시군구코드(5자리) /
#'   법정동코드(5자리). [brhub_find_region()] 으로 찾을 수 있다.
#' @param bun,ji 본번 / 부번. 1~4자리 숫자 (자동으로 4자리 0 채움).
#'   `address` 에 번지가 있으면 거기서 가져온다.
#' @param plat_gb_cd 대지구분. `"0"` 대지, `"1"` 산, `"2"` 블록.
#' @param start_date,end_date 선택. 생성일자 범위 (YYYYMMDD).
#' @param service_key 인증키. 기본값은 [brhub_get_key()].
#' @param max_rows 최대 수신 행 수 (기본 10000). `Inf` 면 전부.
#' @param timeout 요청당 타임아웃(초). 기본 30.
#' @param verbose `TRUE` (기본) 면 진행 상황 표시.
#'
#' @return `tibble`. 컬럼은 API 응답 항목을 snake_case 로 바꾼 이름
#'   (`platPlc` → `plat_plc`). 면적·비율·개수 항목은 숫자, 코드·날짜는
#'   문자다. `attr(result, "total_count")` 에 서버의 전체 건수가 있다.
#'
#' @examples
#' \dontrun{
#' brhub_set_key("...")
#'
#' brhub_title("서울 강남구 역삼동 736")          # 표제부
#' brhub_floor("서울 강남구 역삼동 736")          # 층별개요
#' brhub_get("jijigu", address = "강남구 대치동 316")
#'
#' # 코드로 직접
#' brhub_title(sigungu_cd = "11680", bjdong_cd = "10100", bun = 736, ji = 0)
#'
#' # 메뉴로 묻기
#' df <- brhub()
#' }
#'
#' @export
brhub_get <- function(type, address = NULL,
                      sigungu_cd = NULL, bjdong_cd = NULL,
                      bun = NULL, ji = NULL, plat_gb_cd = NULL,
                      start_date = NULL, end_date = NULL,
                      service_key = NULL, max_rows = 10000,
                      timeout = 30L, verbose = TRUE) {
  info <- .resolve_type(type)

  if (!is.null(address)) {
    if (!is.null(sigungu_cd) || !is.null(bjdong_cd)) {
      stop("`address` 와 `sigungu_cd`/`bjdong_cd` 는 함께 쓸 수 없습니다.",
           call. = FALSE)
    }
    a <- .parse_address(address)
    sigungu_cd <- a$sigungu_cd
    bjdong_cd  <- a$bjdong_cd
    bun <- bun %||% a$bun
    ji  <- ji %||% a$ji
    plat_gb_cd <- plat_gb_cd %||% a$plat_gb_cd
    if (isTRUE(verbose)) {
      lot <- if (is.null(bun)) "(동 전체)" else sprintf(
        "%s%s%s", if (identical(plat_gb_cd, "1")) "산 " else "",
        bun, if (!is.null(ji) && !ji %in% c("0", "0000")) paste0("-", ji) else "")
      cli::cli_alert_info(sprintf("%s %s  [%s-%s]", a$region_name, lot,
                                  sigungu_cd, bjdong_cd))
    }
  }
  if (is.null(sigungu_cd) || is.null(bjdong_cd)) {
    stop("`address` 또는 `sigungu_cd` + `bjdong_cd` 가 필요합니다.",
         call. = FALSE)
  }

  query <- list(
    sigunguCd = .check_code5(sigungu_cd, "sigungu_cd"),
    bjdongCd  = .check_code5(bjdong_cd, "bjdong_cd")
  )
  if (!is.null(plat_gb_cd)) {
    plat_gb_cd <- as.character(plat_gb_cd)
    if (!plat_gb_cd %in% c("0", "1", "2")) {
      stop("`plat_gb_cd` 는 \"0\"(대지), \"1\"(산), \"2\"(블록) 중 하나입니다.",
           call. = FALSE)
    }
    query$platGbCd <- plat_gb_cd
  }
  b <- .pad4(bun, "bun")
  j <- .pad4(ji, "ji")
  if (is.null(b) && !is.null(j)) {
    stop("`ji` 는 `bun` 과 함께 지정해야 합니다.", call. = FALSE)
  }
  if (!is.null(b)) query$bun <- b
  if (!is.null(j)) query$ji <- j
  sd <- .check_date8(start_date, "start_date")
  ed <- .check_date8(end_date, "end_date")
  if (!is.null(sd)) query$startDate <- sd
  if (!is.null(ed)) query$endDate <- ed

  if (is.null(service_key) || !nzchar(service_key)) {
    service_key <- brhub_get_key()
  }
  if (!nzchar(service_key)) {
    stop("인증키가 필요합니다. `brhub_set_key(...)` 로 설정하세요.",
         call. = FALSE)
  }
  service_key <- utils::URLdecode(service_key)

  .fetch_all(type, query, service_key, max_rows = max_rows,
             timeout = timeout, verbose = verbose)
}

#' @rdname brhub_get
#' @param x `brhub()` 전용. 대장 종류(`type`) 문자열, 또는 주소 열이 있는
#'   데이터프레임 (이 경우 [brhub_bind()] 로 넘어간다). 생략하면 메뉴로 묻는다.
#' @param ... [brhub_get()] (데이터프레임이면 [brhub_bind()]) 에 그대로
#'   전달되는 인자.
#' @export
brhub <- function(x = NULL, address = NULL, ...) {
  # brhub(df, ...) — 데이터프레임을 주면 일괄 조회·결합으로 넘긴다.
  if (is.data.frame(x)) {
    return(brhub_bind(x, address = address, ...))
  }
  dots <- list(...)
  # brhub("title", ...) 와 brhub(type = "title", ...) 둘 다 받는다.
  type <- x
  if (is.null(type) && !is.null(dots$type)) type <- dots$type
  dots$type <- NULL
  has_codes <- !is.null(dots$sigungu_cd) && !is.null(dots$bjdong_cd)
  if (is.null(type)) {
    if (!.is_interactive()) {
      stop("비대화형 환경에서는 `type` 을 직접 지정해야 합니다.", call. = FALSE)
    }
    tt <- brhub_types()
    cli::cli_h2("[ 1 / 2 ] 건축물대장 종류")
    pick <- .menu_prompt(
      sprintf("%s  (%s)", tt$label, tt$type),
      sprintf("종류를 선택하세요 (1-%d, 0=취소): ", nrow(tt)))
    if (pick == 0L) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
    type <- tt$type[pick]
  }
  if (is.null(address) && !has_codes) {
    if (!.is_interactive()) {
      stop("비대화형 환경에서는 `address` 를 직접 지정해야 합니다.",
           call. = FALSE)
    }
    cli::cli_h2("[ 2 / 2 ] 주소")
    address <- trimws(.ask_line(
      "지번 주소 (예: 강남구 역삼동 736, 빈 입력=취소): "))
    if (!nzchar(address)) {
      cli::cli_alert_warning("취소되었습니다.")
      return(invisible(NULL))
    }
  }
  do.call(brhub_get, c(list(type = type, address = address), dots))
}

#' @rdname brhub_get
#' @export
brhub_title <- function(address = NULL, ...) {
  brhub_get("title", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_recap_title <- function(address = NULL, ...) {
  brhub_get("recap_title", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_basis <- function(address = NULL, ...) {
  brhub_get("basis", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_floor <- function(address = NULL, ...) {
  brhub_get("floor", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_atch_jibun <- function(address = NULL, ...) {
  brhub_get("atch_jibun", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_expos_area <- function(address = NULL, ...) {
  brhub_get("expos_area", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_wclf <- function(address = NULL, ...) {
  brhub_get("wclf", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_hsprc <- function(address = NULL, ...) {
  brhub_get("hsprc", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_expos <- function(address = NULL, ...) {
  brhub_get("expos", address = address, ...)
}

#' @rdname brhub_get
#' @export
brhub_jijigu <- function(address = NULL, ...) {
  brhub_get("jijigu", address = address, ...)
}
