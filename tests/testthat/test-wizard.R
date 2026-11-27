.w_body <- function(n) paste0(
  '<?xml version="1.0" encoding="UTF-8"?><response><header>',
  "<resultCode>00</resultCode><resultMsg>NORMAL SERVICE</resultMsg></header>",
  "<body><items>",
  paste(rep("<item><rnum>1</rnum><bldNm>X</bldNm></item>", n), collapse = ""),
  sprintf("</items><totalCount>%d</totalCount></body></response>", n))

.w_resp <- function(req, ...) httr2::response(
  status_code = 200L,
  headers = list(`Content-Type` = "application/xml; charset=utf-8"),
  body = charToRaw(.w_body(1L)))

# 준비된 답을 차례로 돌려주는 가짜 입력
.answers <- function(x) {
  i <- 0L
  function(prompt) {
    i <<- i + 1L
    if (i > length(x)) stop("예상보다 많은 질문: ", prompt)
    x[i]
  }
}

.wizard_env <- function() {
  env <- new.env()
  env$addr_df <- data.frame(이름 = c("A", "B"),
                            주소 = c("강남구 역삼동 1", "강남구 역삼동 2"))
  env$other <- data.frame(x = 1:2, loc = c("강남구 역삼동 3", "y"))
  env$not_a_df <- 1:3
  env
}

test_that("brhub_bind() with no arguments walks through every prompt", {
  withr::local_options(BRHub.molit.data_env = .wizard_env())
  testthat::local_mocked_bindings(req_perform = .w_resp, .package = "httr2")
  testthat::local_mocked_bindings(
    # df 1번, 종류 2번, 주소 열 Enter(자동), 빈 행 n, 번지 Enter, 건수 50, 진행 y
    .ask_line = .answers(c("1", "2", "", "n", "", "50", "y")),
    .is_interactive = function() TRUE
  )
  out <- NULL
  capture.output(out <- brhub_bind(service_key = "K", verbose = FALSE))
  expect_s3_class(out, "tbl_df")
  expect_equal(attr(out, "type"), "recap_title")
  expect_equal(out$이름, c("A", "B"))
  expect_equal(out$bld_nm, c("X", "X"))
})

test_that("several types can be picked with commas; column picked by number", {
  withr::local_options(BRHub.molit.data_env = .wizard_env())
  testthat::local_mocked_bindings(req_perform = .w_resp, .package = "httr2")
  testthat::local_mocked_bindings(
    # df 2번(other), 종류 1,10, 주소 열 2번(loc), 나머지 Enter, 진행 Enter
    .ask_line = .answers(c("2", "1, 10", "2", "", "", "", "")),
    .is_interactive = function() TRUE
  )
  out <- NULL
  capture.output(out <- brhub_bind(service_key = "K", verbose = FALSE))
  expect_named(out, c("title", "jijigu"))
  expect_equal(out$title$brhub_status, c("ok", "bad_address"))
})

test_that("arguments given up front are not asked again", {
  withr::local_options(BRHub.molit.data_env = .wizard_env())
  testthat::local_mocked_bindings(req_perform = .w_resp, .package = "httr2")
  testthat::local_mocked_bindings(
    # df 만 고르고 바로 진행 확인
    .ask_line = .answers(c("1", "y")),
    .is_interactive = function() TRUE
  )
  out <- NULL
  capture.output(out <- brhub_bind(
    type = "floor", address = "주소", keep_empty = TRUE,
    require_lot = TRUE, max_rows = 10, service_key = "K", verbose = FALSE))
  expect_equal(attr(out, "type"), "floor")
})

test_that("cancelling at any prompt returns NULL without calling the API", {
  calls <- 0L
  withr::local_options(BRHub.molit.data_env = .wizard_env())
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      .w_resp(req)
    },
    .package = "httr2")
  for (ans in list("0", c("1", "0"), c("1", "1", "0"),
                   c("1", "1", "", "", "", "q"),
                   c("1", "1", "", "", "", "", "n"))) {
    testthat::local_mocked_bindings(
      .ask_line = .answers(ans), .is_interactive = function() TRUE)
    out <- "x"
    capture.output(suppressMessages(out <- brhub_bind(service_key = "K")))
    expect_null(out)
  }
  expect_equal(calls, 0L)
})

test_that("wizard needs an interactive session and a data frame to pick", {
  testthat::local_mocked_bindings(.is_interactive = function() FALSE)
  expect_error(brhub_bind(), "비대화형")
  testthat::local_mocked_bindings(.is_interactive = function() TRUE)
  withr::local_options(BRHub.molit.data_env = new.env())
  expect_error(capture.output(brhub_bind()), "데이터프레임이 없습니다")
})

test_that("giving data skips the wizard entirely", {
  testthat::local_mocked_bindings(req_perform = .w_resp, .package = "httr2")
  testthat::local_mocked_bindings(
    .ask_line = function(prompt) stop("물어보면 안 됨"),
    .is_interactive = function() TRUE)
  out <- brhub_bind(data.frame(주소 = "강남구 역삼동 1"),
                    service_key = "K", verbose = FALSE)
  expect_equal(attr(out, "type"), "title")
})

test_that(".ask_yn and max-rows prompt parse answers", {
  testthat::local_mocked_bindings(.ask_line = .answers(c("", "N", "ㅇ", "?")))
  expect_true(.ask_yn("?", default = TRUE))
  expect_false(.ask_yn("?", default = TRUE))
  expect_true(.ask_yn("?", default = FALSE))
  expect_false(.ask_yn("?", default = FALSE))
  testthat::local_mocked_bindings(.ask_line = .answers(c("", "0", "2,500")))
  expect_equal(.wizard_ask_max_rows(), 1000)
  expect_equal(.wizard_ask_max_rows(), Inf)
  expect_equal(.wizard_ask_max_rows(), 2500)
})
