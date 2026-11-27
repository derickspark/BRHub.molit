# 법정동 코드표 (행정안전부 공시) — inst/extdata/lawd_codes.txt
# 건축물대장 API 는 시군구코드(5) + 법정동코드(5) 를 받는다.

.region_table <- function() {
  if (exists(".regions", envir = .pkg_env, inherits = FALSE)) {
    return(get(".regions", envir = .pkg_env))
  }
  path <- system.file("extdata", "lawd_codes.txt", package = "BRHub.molit")
  if (!nzchar(path)) {
    stop("`lawd_codes.txt` 자료 파일을 찾을 수 없습니다.", call. = FALSE)
  }
  raw <- readLines(path, encoding = "UTF-8", warn = FALSE)
  if (length(raw) >= 1L) raw <- raw[-1L]
  raw <- raw[nzchar(trimws(raw))]
  parts <- strsplit(raw, "\t", fixed = TRUE)
  parts <- parts[vapply(parts, function(x) length(x) >= 3L, logical(1L))]
  code   <- trimws(vapply(parts, `[`, character(1L), 1L))
  name   <- trimws(vapply(parts, `[`, character(1L), 2L))
  status <- trimws(vapply(parts, `[`, character(1L), 3L))
  keep <- status == "존재" & nchar(code) == 10L &
    substr(code, 6L, 10L) != "00000"
  df <- tibble::tibble(
    sigungu_cd = substr(code[keep], 1L, 5L),
    bjdong_cd  = substr(code[keep], 6L, 10L),
    name       = name[keep]
  )
  assign(".regions", df, envir = .pkg_env)
  df
}

#' 주소 키워드로 시군구코드 / 법정동코드 찾기
#'
#' 공백으로 나눈 키워드를 **모두** 포함하는 법정동(읍·면·동·리)을 찾는다.
#' 여기서 얻은 `sigungu_cd` / `bjdong_cd` 를 [brhub_get()] 에 넘길 수 있다.
#'
#' @param keyword 주소 키워드. 예: `"강남구 역삼동"`, `"양평읍 양근리"`.
#' @param limit 최대 반환 행 수 (기본 50).
#'
#' @return `tibble` — `sigungu_cd` (5자리), `bjdong_cd` (5자리), `name`.
#'
#' @examples
#' \dontrun{
#' brhub_find_region("강남구 역삼동")
#' }
#'
#' @export
brhub_find_region <- function(keyword, limit = 50L) {
  tokens <- .split_tokens(keyword)
  if (length(tokens) == 0L) {
    stop("`keyword` 가 비어 있습니다.", call. = FALSE)
  }
  hit <- .match_region(tokens)
  utils::head(hit, limit)
}

.split_tokens <- function(x) {
  x <- trimws(as.character(x %||% ""))
  if (length(x) != 1L || !nzchar(x)) return(character(0))
  tk <- strsplit(x, "[[:space:]]+")[[1L]]
  tk[nzchar(tk)]
}

# 흔히 쓰는 시도 줄임말 → 정식 명칭에 들어 있는 글자열
.SIDO_ALIAS <- c(
  "서울" = "서울특별시", "서울시" = "서울특별시",
  "부산" = "부산광역시", "부산시" = "부산광역시",
  "대구" = "대구광역시", "대구시" = "대구광역시",
  "인천" = "인천광역시", "인천시" = "인천광역시",
  "광주" = "광주광역시", "대전" = "대전광역시", "대전시" = "대전광역시",
  "울산" = "울산광역시", "울산시" = "울산광역시",
  "세종" = "세종특별자치시", "세종시" = "세종특별자치시",
  "경기" = "경기도", "강원" = "강원특별자치도", "강원도" = "강원특별자치도",
  "충북" = "충청북도", "충남" = "충청남도",
  "전북" = "전북특별자치도", "전라북도" = "전북특별자치도",
  "전남" = "전라남도", "경북" = "경상북도", "경남" = "경상남도",
  "제주" = "제주특별자치도", "제주도" = "제주특별자치도"
)

.match_region <- function(tokens) {
  d <- .region_table()
  # 첫 단어가 시도 줄임말이면 정식 명칭으로 바꾼다.
  if (length(tokens) >= 2L && tokens[1L] %in% names(.SIDO_ALIAS)) {
    tokens[1L] <- unname(.SIDO_ALIAS[tokens[1L]])
  }
  ok <- rep(TRUE, nrow(d))
  for (tk in tokens) ok <- ok & grepl(tk, d$name, fixed = TRUE)
  d[ok, , drop = FALSE]
}

# 키워드로 법정동 하나를 확정한다. 여러 개면 좁혀 보고, 안 되면 에러.
.resolve_region <- function(tokens) {
  hit <- .match_region(tokens)
  if (nrow(hit) == 0L) {
    stop(sprintf(paste0(
      "'%s' 와 일치하는 법정동이 없습니다 (지번 주소만 지원, 도로명 주소 불가). ",
      "brhub_find_region() 으로 확인하세요."),
      paste(tokens, collapse = " ")), call. = FALSE)
  }
  if (nrow(hit) > 1L) {
    # 이름의 마지막 단어가 마지막 키워드와 정확히 같은 것 우선
    last_word <- vapply(strsplit(hit$name, " ", fixed = TRUE),
                        function(w) w[length(w)], character(1L))
    exact <- hit[last_word == tokens[length(tokens)], , drop = FALSE]
    if (nrow(exact) >= 1L) hit <- exact
  }
  if (nrow(hit) > 1L) {
    show <- utils::head(hit, 10L)
    stop(sprintf(
      "'%s' 가 %d개 법정동과 일치합니다. 시·군·구를 함께 적어 주세요:\n%s%s",
      paste(tokens, collapse = " "), nrow(hit),
      paste(sprintf("  %s (%s-%s)", show$name, show$sigungu_cd,
                    show$bjdong_cd), collapse = "\n"),
      if (nrow(hit) > 10L) "\n  ..." else ""
    ), call. = FALSE)
  }
  hit
}

# "서울 강남구 역삼동 736-1" / "... 산 12" → 코드 + 번지.
# 실제 자료의 주소는 번지 뒤에 건물명·층·괄호 설명이 붙는 일이 많으므로
# ("... 역삼동 736번지 성홍타워 3층"), 지역명 뒤에 처음 나오는 번지 꼴
# 단어까지만 쓰고 그 뒤는 버린다.
.parse_address <- function(address) {
  address <- gsub("\\([^)]*\\)", " ", as.character(address %||% ""))
  address <- gsub(",", " ", address, fixed = TRUE)
  tokens <- .split_tokens(address)
  if (length(tokens) == 0L) {
    stop("주소가 비어 있습니다.", call. = FALSE)
  }
  bun <- NULL
  ji <- NULL
  plat_gb_cd <- NULL
  lot_re <- "^(\uc0b0)?([0-9]+)(-([0-9]+))?(\ubc88\uc9c0)?$"
  is_lot <- grepl(lot_re, tokens)
  is_lot[1L] <- FALSE
  if (any(is_lot)) {
    k <- which(is_lot)[1L]
    m <- regmatches(tokens[k], regexec(lot_re, tokens[k]))[[1L]]
    is_san <- nzchar(m[2L])
    bun <- m[3L]
    ji <- if (nzchar(m[5L])) m[5L] else "0"
    tokens <- tokens[seq_len(k - 1L)]
    if (length(tokens) >= 1L && tokens[length(tokens)] == "\uc0b0") {
      is_san <- TRUE
      tokens <- tokens[-length(tokens)]
    }
    plat_gb_cd <- if (is_san) "1" else "0"
  }
  if (length(tokens) == 0L || grepl(lot_re, tokens[1L])) {
    stop("주소에 시·군·구 / 읍·면·동 이름이 필요합니다. 예: \"강남구 역삼동 736\"",
         call. = FALSE)
  }
  region <- .resolve_region(tokens)
  list(
    sigungu_cd = region$sigungu_cd,
    bjdong_cd  = region$bjdong_cd,
    region_name = region$name,
    bun = bun, ji = ji, plat_gb_cd = plat_gb_cd
  )
}
