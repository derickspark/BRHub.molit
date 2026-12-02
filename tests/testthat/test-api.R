.xml_body <- function(n_items, total, start = 1L) {
  items <- vapply(seq_len(n_items), function(i) sprintf(
    "<item><rnum>%d</rnum><sigunguCd>11680</sigunguCd><bun>0736</bun><bldNm>건물%d</bldNm><totArea>100.5</totArea></item>",
    start + i - 1L, start + i - 1L), character(1L))
  paste0(
    '<?xml version="1.0" encoding="UTF-8"?><response><header>',
    "<resultCode>00</resultCode><resultMsg>NORMAL SERVICE</resultMsg></header>",
    "<body><items>", paste(items, collapse = ""), "</items>",
    "<numOfRows>100</numOfRows><pageNo>1</pageNo>",
    sprintf("<totalCount>%d</totalCount></body></response>", total)
  )
}

.resp <- function(body, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list(`Content-Type` = "application/xml; charset=utf-8"),
    body = charToRaw(body)
  )
}

.page_of <- function(req) {
  as.integer(sub(".*[?&]pageNo=([0-9]+).*", "\\1", req$url))
}

test_that("brhub_types lists 10 operations", {
  tt <- brhub_types()
  expect_equal(nrow(tt), 10L)
  expect_true(all(grepl("^getBr", tt$operation)))
  expect_error(brhub_get("nope", address = "강남구 역삼동 1",
                         service_key = "K"), "알 수 없는 대장 종류")
})

test_that("single page: query is built from the address", {
  seen <- NULL
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      seen <<- req$url
      .resp(.xml_body(1L, 1L))
    },
    .package = "httr2"
  )
  df <- brhub_title("서울 강남구 역삼동 736", service_key = "K",
                    verbose = FALSE)
  expect_s3_class(df, "tbl_df")
  expect_equal(nrow(df), 1L)
  expect_equal(df$bun, "0736")
  expect_equal(df$tot_area, 100.5)
  expect_equal(attr(df, "total_count"), 1L)
  expect_match(seen, "BldRgstHubService/getBrTitleInfo")
  expect_match(seen, "sigunguCd=11680")
  expect_match(seen, "bjdongCd=10100")
  expect_match(seen, "bun=0736")
  expect_match(seen, "ji=0000")
  expect_match(seen, "platGbCd=0")
  expect_match(seen, "numOfRows=100")
})

test_that("pagination collects every page", {
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      p <- .page_of(req)
      n <- if (p < 3L) 100L else 50L
      .resp(.xml_body(n, 250L, start = (p - 1L) * 100L + 1L))
    },
    .package = "httr2"
  )
  df <- brhub_get("floor", sigungu_cd = "11680", bjdong_cd = "10100",
                  service_key = "K", verbose = FALSE)
  expect_equal(calls, 3L)
  expect_equal(nrow(df), 250L)
  expect_equal(df$rnum, as.numeric(1:250))
})

test_that("max_rows truncates with a warning", {
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      .resp(.xml_body(100L, 5000L, start = (.page_of(req) - 1L) * 100L + 1L))
    },
    .package = "httr2"
  )
  expect_warning(
    df <- brhub_expos(sigungu_cd = "11680", bjdong_cd = "10600",
                      service_key = "K", max_rows = 150, verbose = FALSE),
    "5,000건 중 150건"
  )
  expect_equal(calls, 2L)
  expect_equal(nrow(df), 150L)
  expect_equal(attr(df, "total_count"), 5000L)
})

test_that("zero results → empty tibble", {
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) .resp(.xml_body(0L, 0L)),
    .package = "httr2"
  )
  df <- brhub_wclf("강남구 역삼동 736", service_key = "K", verbose = FALSE)
  expect_equal(nrow(df), 0L)
})

test_that("HTTP 403 auth error shows code and hint", {
  err <- paste0(
    '<?xml version="1.0"?><OpenAPI_ServiceResponse><cmmMsgHeader>',
    "<errMsg>SERVICE_KEY_IS_NOT_REGISTERED_ERROR</errMsg>",
    "<returnAuthMsg>x</returnAuthMsg>",
    "<returnReasonCode>30</returnReasonCode>",
    "</cmmMsgHeader></OpenAPI_ServiceResponse>")
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) .resp(err, status = 403L),
    .package = "httr2"
  )
  expect_error(
    brhub_title("강남구 역삼동 736", service_key = "K", verbose = FALSE),
    "HTTP 403, 코드=30.*활용신청"
  )
})

test_that("argument validation", {
  expect_error(brhub_title(service_key = "K"), "address")
  expect_error(brhub_title("강남구 역삼동 736", sigungu_cd = "11680",
                           service_key = "K"), "함께 쓸 수 없습니다")
  expect_error(brhub_title(sigungu_cd = "1168", bjdong_cd = "10100",
                           service_key = "K"), "5자리")
  expect_error(brhub_title(sigungu_cd = "11680", bjdong_cd = "10100",
                           ji = 1, service_key = "K"), "`bun` 과 함께")
  withr::with_envvar(c(BRHUB_MOLIT_KEY = "", RTDOWN_MOLIT_KEY = ""), {
    expect_error(brhub_title("강남구 역삼동 736", verbose = FALSE),
                 "인증키가 필요")
  })
  expect_error(brhub(), "비대화형")
})

test_that("key helpers: set/get and rtdown fallback", {
  withr::with_envvar(c(BRHUB_MOLIT_KEY = "", RTDOWN_MOLIT_KEY = "R"), {
    expect_equal(brhub_get_key(), "R")
    brhub_set_key("B")
    expect_equal(brhub_get_key(), "B")
  })
  expect_error(brhub_set_key(""), "비어있지 않은")
})

test_that("transient failures (DNS, 503) are retried", {
  waits <- numeric(0)
  testthat::local_mocked_bindings(.sleep = function(secs) {
    waits <<- c(waits, secs)
  })
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      if (calls == 1L) stop("Could not resolve host: apis.data.go.kr")
      if (calls == 2L) return(.resp("Service Unavailable", status = 503L))
      .resp(.xml_body(1L, 1L))
    },
    .package = "httr2")
  df <- brhub_title("강남구 역삼동 736", service_key = "K", verbose = FALSE)
  expect_equal(nrow(df), 1L)
  expect_equal(calls, 3L)
  expect_equal(waits, c(2, 5))
})

test_that("persistent network failure gives a clear message; auth is not retried", {
  testthat::local_mocked_bindings(.sleep = function(secs) NULL)
  calls <- 0L
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      stop("Could not resolve host: apis.data.go.kr")
    },
    .package = "httr2")
  expect_error(
    brhub_title("강남구 역삼동 736", service_key = "K", verbose = FALSE),
    "네트워크 오류.*Could not resolve host.*2회 재시도")
  expect_equal(calls, 3L)
  withr::local_options(BRHub.molit.retries = 0L)
  calls <- 0L
  expect_error(
    brhub_title("강남구 역삼동 736", service_key = "K", verbose = FALSE),
    "네트워크 오류")
  expect_equal(calls, 1L)
})
