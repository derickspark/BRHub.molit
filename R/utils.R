# camelCase → snake_case  (mgmBldrgstPk → mgm_bldrgst_pk)
.to_snake <- function(x) {
  tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", x))
}

# 숫자로 바꿀 항목: 면적·비율·개수 계열과 몇몇 개별 항목.
# 코드(sigunguCd, bun, ...)·날짜(...Day)·PK 는 앞자리 0 보존을 위해 문자로 둔다.
.is_numeric_tag <- function(tag) {
  grepl("(Area|area|Rat|Cnt|cnt)$", tag) |
    tag %in% c("rnum", "heit", "hsprc", "engrEpi", "gnBldCert",
               "itgBldCert", "flrNo")
}

.rows_to_tibble <- function(rows) {
  if (length(rows) == 0L) return(tibble::tibble())
  tags <- unique(unlist(lapply(rows, names), use.names = FALSE))
  cols <- lapply(tags, function(tg) {
    v <- vapply(rows, function(r) {
      x <- r[tg]
      if (is.na(x)) "" else unname(x)
    }, character(1L))
    if (.is_numeric_tag(tg)) {
      v[!nzchar(v)] <- NA_character_
      suppressWarnings(as.numeric(gsub(",", "", v, fixed = TRUE)))
    } else {
      v
    }
  })
  names(cols) <- .to_snake(tags)
  tibble::as_tibble(cols)
}

# 번지 4자리 0 채움 ("736" → "0736"). NULL/빈값은 NULL.
.pad4 <- function(x, what = "bun") {
  if (is.null(x)) return(NULL)
  x <- trimws(as.character(x))
  if (length(x) != 1L || is.na(x) || !nzchar(x)) return(NULL)
  if (!grepl("^[0-9]{1,4}$", x)) {
    stop(sprintf("`%s` 는 1~4자리 숫자여야 합니다: %s", what, x),
         call. = FALSE)
  }
  formatC(as.integer(x), width = 4L, flag = "0")
}

.check_code5 <- function(x, what) {
  x <- trimws(as.character(x %||% ""))
  if (length(x) != 1L || !grepl("^[0-9]{5}$", x)) {
    stop(sprintf("`%s` 는 5자리 숫자여야 합니다: %s", what,
                 paste(x, collapse = ",")), call. = FALSE)
  }
  x
}

.check_date8 <- function(x, what) {
  if (is.null(x)) return(NULL)
  x <- gsub("-", "", trimws(as.character(x)), fixed = TRUE)
  if (length(x) != 1L || !grepl("^[0-9]{8}$", x)) {
    stop(sprintf("`%s` 는 YYYYMMDD 형식이어야 합니다: %s", what,
                 paste(x, collapse = ",")), call. = FALSE)
  }
  x
}

# 표준입력 한 줄 / 대화형 여부 — 테스트에서 가로챌 수 있도록 감싼다.
.ask_line <- function(prompt) readline(prompt)
.is_interactive <- function() interactive()

# y/n 확인. 빈 입력은 default.
.ask_yn <- function(prompt, default = TRUE) {
  ans <- tolower(trimws(.ask_line(prompt)))
  if (ans == "") return(default)
  if (ans %in% c("y", "yes", "\uc608", "\u3147", "1")) return(TRUE)
  if (ans %in% c("n", "no", "\uc544\ub2c8\uc624", "\u3134", "0")) return(FALSE)
  default
}

# 번호 메뉴 (0 = 취소). default 가 있으면 빈 입력은 default.
.menu_prompt <- function(choices, prompt, max_attempts = 5L,
                         default = NULL) {
  for (i in seq_along(choices)) {
    cat(sprintf("  %2d: %s\n", i, choices[i]))
  }
  cat("   0: 취소\n")
  attempts <- 0L
  repeat {
    attempts <- attempts + 1L
    val <- trimws(.ask_line(prompt))
    if (val == "" && !is.null(default)) return(as.integer(default))
    if (val == "" || val == "0") return(0L)
    n <- suppressWarnings(as.integer(val))
    if (!is.na(n) && n >= 1L && n <= length(choices)) return(n)
    cat(sprintf("  올바른 번호(1~%d, 0=취소)를 입력하세요.\n",
                length(choices)))
    if (attempts >= max_attempts) {
      cat("  입력 횟수 초과 \u2014 취소합니다.\n")
      return(0L)
    }
  }
}
