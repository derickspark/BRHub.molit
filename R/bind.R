#' 주소가 담긴 데이터프레임에 건축물대장 붙이기
#'
#' 데이터프레임의 주소 열을 읽어 주소마다 건축물대장을 조회하고, 결과를
#' 원래 행 옆에 붙여 하나의 `tibble` 로 돌려준다. 같은 주소는 한 번만
#' 조회한다.
#'
#' @section 선택창 모드:
#' 인자 없이 `brhub_bind()` 만 실행하면 (대화형 세션에서) 다음을 차례로
#' 묻는다: (1) 데이터프레임 (2) 대장 종류 — 여러 개는 쉼표로 (3) 주소 열
#' (4) 결과 없는 행 유지 여부 (5) 번지 없는 주소 처리 (6) 주소당 최대 건수,
#' 그리고 조회 계획을 보여 준 뒤 진행 여부를 확인한다. 미리 인자로 준
#' 항목은 묻지 않는다. `data` 를 주면 선택창 없이 기본값으로 바로 실행한다.
#'
#' 한 주소에 대장이 여러 건이면 (한 필지에 건물 여러 동, 층별개요 등)
#' 원래 행이 그 수만큼 반복된다. 조회 결과가 없거나 실패한 행은 대장
#' 열이 `NA` 인 채로 남는다 (`keep_empty = FALSE` 면 뺀다).
#'
#' @param data 주소 열이 있는 데이터프레임. 문자 벡터를 주면 `address`
#'   열 하나짜리 데이터프레임으로 본다. **생략하면 선택창 모드**로
#'   들어가 작업공간의 데이터프레임 목록에서 고른다.
#' @param address 주소 열 이름. 생략하면 `주소`, `지번주소`, `소재지`,
#'   `address`, `addr`, `plat_plc` 중 있는 열을 쓴다.
#' @param type 대장 종류 ([brhub_types()] 참고). 생략하면 `"title"` (표제부).
#'   여러 개를 주면 종류별 `tibble` 을 담은 이름 붙은 리스트를 돌려준다.
#' @param keep_empty `TRUE` (생략 시 기본) 면 결과가 없거나 실패한 행도 남긴다.
#' @param require_lot `TRUE` (생략 시 기본) 면 번지가 없는 주소는 조회하지 않는다.
#'   번지 없는 주소는 동 전체 (수천 건) 를 받아 오기 때문이다.
#' @param max_rows 주소 하나당 최대 수신 행 수 (생략 시 1000, `Inf` 면
#'   제한 없음).
#' @param max_consecutive_fail 같은 오류로 연속 실패한 주소가 이 수에
#'   이르면 남은 조회를 중단한다 (기본 5, `0` 이면 끄기). 인증 오류나
#'   서버 장애 때 호출 한도를 아끼기 위함. 주소 형식 오류는 세지 않는다.
#' @param service_key,timeout,verbose [brhub_get()] 과 같다.
#'
#' @return `tibble` — 원래 열 + 대장 열 + 상태 열.
#'   * `brhub_status`: `"ok"`, `"no_data"` (결과 0건), `"bad_address"`
#'     (주소를 해석하지 못함), `"error"` (API 오류), `"skipped"` (중단 후
#'     조회하지 않음)
#'   * `brhub_message`: 실패 사유
#'   * `brhub_n`: 그 주소에서 받은 대장 건수
#'
#'   대장 열 이름이 원래 열과 겹치면 뒤에 `_br` 을 붙인다.
#'   `attr(result, "summary")` 에 상태별 주소 수가 있다.
#'
#' @examples
#' \dontrun{
#' brhub_set_key("...")
#' df <- data.frame(
#'   이름 = c("A", "B"),
#'   주소 = c("서울 강남구 역삼동 736", "서울특별시 강남구 대치동 316번지")
#' )
#' out <- brhub_bind()                         # 선택창으로 모두 입력
#' out <- brhub_bind(df)                       # 표제부
#' out <- brhub_bind(df, type = "recap_title") # 총괄표제부
#' out <- brhub_bind(df, address = "주소", type = c("title", "jijigu"))
#' }
#'
#' @export
brhub_bind <- function(data, address = NULL, type = NULL,
                       keep_empty = NULL, require_lot = NULL,
                       max_rows = NULL, max_consecutive_fail = 5L,
                       service_key = NULL, timeout = 30L, verbose = TRUE) {
  # 선택창 모드: data 없이 brhub_bind() 로 부르면, 주지 않은 항목을
  # 차례로 묻는다. data 를 주면 묻지 않고 기본값을 쓴다.
  wizard <- missing(data)
  n_steps <- 6L
  cancel <- function() {
    cli::cli_alert_warning("취소되었습니다.")
    invisible(NULL)
  }
  if (wizard) {
    if (!.is_interactive()) {
      stop("비대화형 환경에서는 `data` 를 직접 지정해야 합니다.",
           call. = FALSE)
    }
    cli::cli_h2(sprintf("[ 1 / %d ] 주소가 담긴 데이터프레임", n_steps))
    data <- .wizard_pick_data()
    if (is.null(data)) return(cancel())
  }

  if (is.character(data) && is.null(dim(data))) {
    data <- tibble::tibble(address = data)
    address <- address %||% "address"
  }
  if (!is.data.frame(data)) {
    stop("`data` 는 데이터프레임 또는 주소 문자 벡터여야 합니다.",
         call. = FALSE)
  }
  data <- tibble::as_tibble(data)

  if (wizard) {
    if (is.null(type)) {
      cli::cli_h2(sprintf("[ 2 / %d ] 건축물대장 종류", n_steps))
      type <- .wizard_pick_types()
      if (is.null(type)) return(cancel())
    }
    if (is.null(address)) {
      cli::cli_h2(sprintf("[ 3 / %d ] 주소 열", n_steps))
      address <- .wizard_pick_column(data)
      if (is.null(address)) return(cancel())
    }
    if (is.null(keep_empty)) {
      cli::cli_h2(sprintf("[ 4 / %d ] 결과 없는 행", n_steps))
      keep_empty <- .ask_yn(
        "조회 결과가 없거나 실패한 행도 남길까요? (Y/n): ", default = TRUE)
    }
    if (is.null(require_lot)) {
      cli::cli_h2(sprintf("[ 5 / %d ] 번지 없는 주소", n_steps))
      require_lot <- .ask_yn(paste0(
        "번지 없는 주소는 건너뛸까요? ",
        "(n 이면 동 전체를 받아 옵니다) (Y/n): "), default = TRUE)
    }
    if (is.null(max_rows)) {
      cli::cli_h2(sprintf("[ 6 / %d ] 주소당 최대 건수", n_steps))
      max_rows <- .wizard_ask_max_rows()
      if (is.null(max_rows)) return(cancel())
    }
  }
  type        <- type %||% "title"
  keep_empty  <- keep_empty %||% TRUE
  require_lot <- require_lot %||% TRUE
  max_rows    <- max_rows %||% 1000

  col <- .pick_address_col(data, address)

  type <- as.character(type)
  for (t in type) .resolve_type(t)

  if (wizard) {
    labels <- vapply(type, function(t) .TYPES[[t]]$label, character(1L))
    n_addr <- length(unique(trimws(as.character(data[[col]]))))
    cli::cli_h2("조회 계획")
    cli::cli_ul(c(
      sprintf("자료    : %s행, 주소 열 `%s`",
              format(nrow(data), big.mark = ","), col),
      sprintf("종류    : %s", paste(labels, collapse = ", ")),
      sprintf("주소 수 : 서로 다른 주소 %s개 \u00d7 종류 %d개 = 최소 %s회 호출",
              format(n_addr, big.mark = ","), length(type),
              format(n_addr * length(type), big.mark = ",")),
      sprintf("옵션    : 빈 행 %s \u00b7 번지 없는 주소 %s \u00b7 주소당 최대 %s건",
              if (isTRUE(keep_empty)) "유지" else "제외",
              if (isTRUE(require_lot)) "건너뜀" else "동 전체 조회",
              if (is.finite(max_rows)) format(max_rows, big.mark = ",")
              else "제한 없음")
    ))
    if (!.ask_yn("진행할까요? (Y/n): ", default = TRUE)) return(cancel())
  }

  if (length(type) > 1L) {
    out <- lapply(type, function(t) {
      brhub_bind(data, address = col, type = t, keep_empty = keep_empty,
                 require_lot = require_lot, max_rows = max_rows,
                 max_consecutive_fail = max_consecutive_fail,
                 service_key = service_key, timeout = timeout,
                 verbose = verbose)
    })
    names(out) <- type
    return(out)
  }
  info <- .resolve_type(type)

  if (is.null(service_key) || !nzchar(service_key)) {
    service_key <- brhub_get_key()
  }
  if (!nzchar(service_key)) {
    stop("인증키가 필요합니다. `brhub_set_key(...)` 로 설정하세요.",
         call. = FALSE)
  }

  addr <- trimws(as.character(data[[col]]))
  addr[is.na(addr)] <- ""
  keys <- unique(addr)
  n <- length(keys)
  if (isTRUE(verbose)) {
    cli::cli_alert_info(sprintf(
      "%s 조회: %s행 · 서로 다른 주소 %s개 (주소 열 `%s`)",
      info$label, format(nrow(data), big.mark = ","),
      format(n, big.mark = ","), col))
  }

  max_fail <- suppressWarnings(as.numeric(max_consecutive_fail %||% 0))
  if (length(max_fail) != 1L || is.na(max_fail) || max_fail <= 0) {
    max_fail <- Inf
  }
  status  <- rep("skipped", n)
  message <- rep("", n)
  results <- vector("list", n)
  streak <- 0L
  last_err <- NULL
  aborted <- FALSE

  pb <- NULL
  if (isTRUE(verbose) && n > 1L) {
    pb <- cli::cli_progress_bar(
      name = sprintf("%s 조회", info$label), total = n,
      format = "[{cli::pb_current}/{cli::pb_total}] {cli::pb_status} │ 경과 {cli::pb_elapsed} │ 남은 ~{cli::pb_eta}",
      clear = FALSE, .auto_close = FALSE)
  }

  for (i in seq_len(n)) {
    a <- keys[i]
    if (!is.null(pb)) {
      cli::cli_progress_update(id = pb, set = i - 1L,
                               status = substr(a, 1L, 40L))
    }
    # 1) 주소 해석 (API 호출 없음)
    parsed <- tryCatch(.parse_address(a), error = function(e) e)
    if (inherits(parsed, "error")) {
      status[i] <- "bad_address"
      message[i] <- strsplit(conditionMessage(parsed), "\n",
                             fixed = TRUE)[[1L]][1L]
      next
    }
    if (isTRUE(require_lot) && is.null(parsed$bun)) {
      status[i] <- "bad_address"
      message[i] <- "주소에 번지가 없습니다 (require_lot = FALSE 로 동 전체 조회 가능)."
      next
    }
    # 2) 조회
    res <- tryCatch(
      withCallingHandlers(
        brhub_get(type,
                  sigungu_cd = parsed$sigungu_cd,
                  bjdong_cd = parsed$bjdong_cd,
                  bun = parsed$bun, ji = parsed$ji,
                  plat_gb_cd = parsed$plat_gb_cd,
                  service_key = service_key, max_rows = max_rows,
                  timeout = timeout, verbose = FALSE),
        warning = function(w) {
          message[i] <<- conditionMessage(w)
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) e
    )
    if (inherits(res, "error")) {
      msg <- conditionMessage(res)
      status[i] <- "error"
      message[i] <- msg
      streak <- if (identical(msg, last_err)) streak + 1L else 1L
      last_err <- msg
      if (streak >= max_fail && i < n) {
        aborted <- TRUE
        break
      }
      next
    }
    streak <- 0L
    last_err <- NULL
    if (nrow(res) == 0L) {
      status[i] <- "no_data"
    } else {
      status[i] <- "ok"
      results[[i]] <- res
    }
  }
  if (!is.null(pb)) {
    cli::cli_progress_update(id = pb, set = if (aborted) i else n)
    cli::cli_progress_done(id = pb)
  }
  if (aborted) {
    warning(sprintf(paste0(
      "같은 오류가 %d회 연속되어 중단했습니다 (주소 %d/%d개 처리). ",
      "마지막 오류: %s"), streak, i, n, last_err), call. = FALSE)
  }

  out <- .bind_results(data, addr, keys, results, status, message,
                       keep_empty = keep_empty)
  tab <- table(factor(status, levels = c("ok", "no_data", "bad_address",
                                         "error", "skipped")))
  attr(out, "summary") <- stats::setNames(as.integer(tab), names(tab))
  attr(out, "aborted") <- aborted
  attr(out, "type") <- type
  if (isTRUE(verbose)) {
    cli::cli_alert_success(sprintf(
      "주소 %d개 중 성공 %d · 결과없음 %d · 주소오류 %d · API오류 %d · 미조회 %d → %s행",
      n, tab[["ok"]], tab[["no_data"]], tab[["bad_address"]],
      tab[["error"]], tab[["skipped"]],
      format(nrow(out), big.mark = ",")))
  }
  out
}

.ADDRESS_COL_CANDIDATES <- c(
  "주소", "지번주소", "소재지",
  "소재지주소", "대지위치",
  "address", "addr", "plat_plc")

.pick_address_col <- function(data, address = NULL) {
  if (!is.null(address)) {
    address <- as.character(address)
    if (length(address) != 1L || !address %in% names(data)) {
      stop(sprintf("주소 열 `%s` 이(가) 데이터에 없습니다. 열 이름: %s",
                   paste(address, collapse = ","),
                   paste(names(data), collapse = ", ")), call. = FALSE)
    }
    return(address)
  }
  hit <- names(data)[tolower(names(data)) %in% .ADDRESS_COL_CANDIDATES]
  if (length(hit) >= 1L) return(hit[1L])
  stop(sprintf(paste0(
    "주소 열을 찾지 못했습니다. `address = \"열이름\"` 으로 지정하세요. ",
    "열 이름: %s"), paste(names(data), collapse = ", ")), call. = FALSE)
}

# 열이 서로 다른 tibble 들을 NA 로 채워 가며 세로로 합친다.
.bind_fill <- function(lst) {
  lst <- lst[!vapply(lst, is.null, logical(1L))]
  if (length(lst) == 0L) return(tibble::tibble())
  all_names <- unique(unlist(lapply(lst, names), use.names = FALSE))
  cols <- lapply(all_names, function(nm) {
    parts <- lapply(lst, function(d) {
      if (nm %in% names(d)) d[[nm]] else rep(NA, nrow(d))
    })
    do.call(c, parts)
  })
  names(cols) <- all_names
  tibble::as_tibble(cols)
}

.bind_results <- function(data, addr, keys, results, status, message,
                          keep_empty = TRUE) {
  n_res <- vapply(results, function(r) if (is.null(r)) 0L else nrow(r),
                  integer(1L))
  reg <- .bind_fill(results)
  # 대장 표에서 주소(key)별 시작 위치
  offset <- cumsum(c(0L, n_res))[seq_along(n_res)]

  key_of_row <- match(addr, keys)
  reps <- n_res[key_of_row]
  out_reps <- if (isTRUE(keep_empty)) pmax(reps, 1L) else reps
  in_idx <- rep(seq_len(nrow(data)), times = out_reps)
  reg_idx <- unlist(lapply(seq_len(nrow(data)), function(r) {
    k <- key_of_row[r]
    if (n_res[k] > 0L) {
      offset[k] + seq_len(n_res[k])
    } else if (isTRUE(keep_empty)) {
      NA_integer_
    } else {
      integer(0)
    }
  }), use.names = FALSE)
  if (is.null(reg_idx)) reg_idx <- integer(0)

  out <- data[in_idx, , drop = FALSE]
  if (ncol(reg) > 0L) {
    reg_part <- reg[reg_idx, , drop = FALSE]
    clash <- names(reg_part) %in% names(out)
    names(reg_part)[clash] <- paste0(names(reg_part)[clash], "_br")
    out <- cbind(out, reg_part)
  }
  k_out <- key_of_row[in_idx]
  out$brhub_status  <- status[k_out]
  out$brhub_message <- message[k_out]
  out$brhub_n       <- n_res[k_out]
  rownames(out) <- NULL
  tibble::as_tibble(out)
}

# ── 선택창 모드 도우미 ─────────────────────────────────────────────

# 작업공간(전역 환경)의 데이터프레임 목록에서 하나를 고른다.
.wizard_pick_data <- function(
    envir = getOption("BRHub.molit.data_env", globalenv())) {
  nms <- ls(envir = envir)
  is_df <- vapply(nms, function(n) {
    is.data.frame(get(n, envir = envir))
  }, logical(1L))
  nms <- nms[is_df]
  if (length(nms) == 0L) {
    stop(paste0(
      "작업공간에 데이터프레임이 없습니다. 주소가 담긴 자료를 먼저 ",
      "불러온 뒤 다시 실행하세요. 예: df <- read.csv(\"주소.csv\")"),
      call. = FALSE)
  }
  labels <- vapply(nms, function(n) {
    d <- get(n, envir = envir)
    hit <- names(d)[tolower(names(d)) %in% .ADDRESS_COL_CANDIDATES]
    sprintf("%s  (%s행 \u00d7 %d열%s)", n,
            format(nrow(d), big.mark = ","), ncol(d),
            if (length(hit)) sprintf(", 주소 열: %s", hit[1L]) else "")
  }, character(1L))
  pick <- .menu_prompt(
    labels,
    sprintf("데이터프레임을 선택하세요 (1-%d, 0=취소): ", length(nms)))
  if (pick == 0L) return(NULL)
  get(nms[pick], envir = envir)
}

# 대장 종류: 번호 하나 또는 쉼표로 여러 개 ("1,10").
.wizard_pick_types <- function(max_attempts = 5L) {
  tt <- brhub_types()
  for (i in seq_len(nrow(tt))) {
    cat(sprintf("  %2d: %s  (%s)\n", i, tt$label[i], tt$type[i]))
  }
  cat("   0: 취소\n")
  for (attempt in seq_len(max_attempts)) {
    val <- trimws(.ask_line(sprintf(
      "종류를 선택하세요 (1-%d, 여러 개는 쉼표 예: 1,10, 0=취소): ",
      nrow(tt))))
    if (val == "" || val == "0") return(NULL)
    parts <- trimws(strsplit(val, "[,[:space:]]+")[[1L]])
    parts <- parts[nzchar(parts)]
    idx <- suppressWarnings(as.integer(parts))
    if (length(idx) >= 1L && !anyNA(idx) &&
        all(idx >= 1L & idx <= nrow(tt))) {
      return(tt$type[unique(idx)])
    }
    cat(sprintf("  올바른 번호(1~%d)를 입력하세요.\n", nrow(tt)))
  }
  cat("  입력 횟수 초과 \u2014 취소합니다.\n")
  NULL
}

# 주소 열: 자동 인식된 열이 있으면 Enter 로 그 열을 고른다.
.wizard_pick_column <- function(data) {
  nms <- names(data)
  hit <- which(tolower(nms) %in% .ADDRESS_COL_CANDIDATES)
  default <- if (length(hit)) hit[1L] else NULL
  labels <- vapply(seq_along(nms), function(i) {
    ex <- as.character(data[[i]])
    ex <- ex[!is.na(ex) & nzchar(ex)]
    sprintf("%s%s  예: %s", nms[i],
            if (identical(i, default)) "  [자동 인식]" else "",
            if (length(ex)) substr(ex[1L], 1L, 30L) else "(빈 열)")
  }, character(1L))
  prompt <- if (is.null(default)) {
    sprintf("주소 열을 선택하세요 (1-%d, 0=취소): ", length(nms))
  } else {
    sprintf("주소 열을 선택하세요 (1-%d, Enter=%d번 %s, 0=취소): ",
            length(nms), default, nms[default])
  }
  pick <- .menu_prompt(labels, prompt, default = default)
  if (pick == 0L) return(NULL)
  nms[pick]
}

.wizard_ask_max_rows <- function(max_attempts = 5L) {
  for (attempt in seq_len(max_attempts)) {
    val <- trimws(.ask_line(
      "주소 하나당 최대 몇 건까지 받을까요? (Enter=1000, 0=제한 없음, q=취소): "))
    if (val == "") return(1000)
    if (tolower(val) == "q") return(NULL)
    n <- suppressWarnings(as.numeric(gsub(",", "", val, fixed = TRUE)))
    if (!is.na(n) && n == 0) return(Inf)
    if (!is.na(n) && n > 0) return(n)
    cat("  숫자를 입력하세요.\n")
  }
  NULL
}
