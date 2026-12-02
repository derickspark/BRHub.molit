.item <- function(bun, name) sprintf(
  "<item><rnum>1</rnum><bun>%s</bun><bldNm>%s</bldNm><totArea>10.5</totArea></item>",
  bun, name)

.body <- function(items) paste0(
  '<?xml version="1.0" encoding="UTF-8"?><response><header>',
  "<resultCode>00</resultCode><resultMsg>NORMAL SERVICE</resultMsg></header>",
  "<body><items>", paste(items, collapse = ""), "</items>",
  sprintf("<totalCount>%d</totalCount></body></response>", length(items)))

.r200 <- function(body, status = 200L) httr2::response(
  status_code = status,
  headers = list(`Content-Type` = "application/xml; charset=utf-8"),
  body = charToRaw(body))

# bun 에 따라 0건 / 1건 / 2건을 돌려주는 가짜 서버
.fake_server <- function(counter = NULL) {
  function(req, ...) {
    if (!is.null(counter)) counter$n <- counter$n + 1L
    bun <- sub(".*[?&]bun=([0-9]+).*", "\\1", req$url)
    items <- switch(
      bun,
      "0001" = .item("0001", "A동"),
      "0002" = c(.item("0002", "B1동"), .item("0002", "B2동")),
      character(0))
    .r200(.body(items))
  }
}

test_that("brhub_bind joins register rows onto the input rows", {
  counter <- new.env(); counter$n <- 0L
  testthat::local_mocked_bindings(req_perform = .fake_server(counter),
                                  .package = "httr2")
  df <- data.frame(
    id = 1:5,
    주소 = c("강남구 역삼동 1", "강남구 역삼동 2", "강남구 역삼동 1",
            "강남구 역삼동 3", "서울 강남구 테헤란로 138"),
    bun = "keep"
  )
  out <- brhub_bind(df, service_key = "K", verbose = FALSE)
  expect_s3_class(out, "tbl_df")
  # 같은 주소는 한 번만 조회: 서로 다른 지번 3개 → 3회
  expect_equal(counter$n, 3L)
  expect_equal(out$id, c(1L, 2L, 2L, 3L, 4L, 5L))
  expect_equal(out$bld_nm, c("A동", "B1동", "B2동", "A동", NA, NA))
  expect_equal(out$brhub_status,
               c("ok", "ok", "ok", "ok", "no_data", "bad_address"))
  expect_equal(out$brhub_n, c(1L, 2L, 2L, 1L, 0L, 0L))
  # 이름이 겹치는 대장 열은 _br 접미사, 원래 열은 그대로
  expect_equal(unique(out$bun), "keep")
  expect_equal(out$bun_br[1:3], c("0001", "0002", "0002"))
  expect_match(out$brhub_message[6], "도로명")
  expect_equal(attr(out, "summary")[["ok"]], 2L)
  expect_equal(attr(out, "summary")[["bad_address"]], 1L)
})

test_that("keep_empty = FALSE drops rows without results", {
  testthat::local_mocked_bindings(req_perform = .fake_server(),
                                  .package = "httr2")
  df <- data.frame(id = 1:3, address = c("강남구 역삼동 1",
                                         "강남구 역삼동 3", "없는동 5"))
  out <- brhub_bind(df, keep_empty = FALSE, service_key = "K",
                    verbose = FALSE)
  expect_equal(out$id, 1L)
})

test_that("address column: auto-detect, explicit, character vector", {
  testthat::local_mocked_bindings(req_perform = .fake_server(),
                                  .package = "httr2")
  out <- brhub_bind(data.frame(loc = "강남구 역삼동 1"), address = "loc",
                    service_key = "K", verbose = FALSE)
  expect_equal(out$bld_nm, "A동")
  out2 <- brhub_bind(c("강남구 역삼동 1", "강남구 역삼동 2"),
                     service_key = "K", verbose = FALSE)
  expect_equal(nrow(out2), 3L)
  expect_error(brhub_bind(data.frame(x = 1), service_key = "K"),
               "주소 열을 찾지 못했습니다")
  expect_error(brhub_bind(data.frame(x = 1), address = "nope",
                          service_key = "K"), "데이터에 없습니다")
  expect_error(brhub_bind(1:3, service_key = "K"), "데이터프레임")
})

test_that("addresses without a lot number are not queried by default", {
  counter <- new.env(); counter$n <- 0L
  testthat::local_mocked_bindings(req_perform = .fake_server(counter),
                                  .package = "httr2")
  out <- brhub_bind(data.frame(주소 = c("강남구 역삼동", "")),
                    service_key = "K", verbose = FALSE)
  expect_equal(counter$n, 0L)
  expect_equal(out$brhub_status, c("bad_address", "bad_address"))
})

test_that("multiple types return a named list; brhub(df) dispatches", {
  testthat::local_mocked_bindings(req_perform = .fake_server(),
                                  .package = "httr2")
  df <- data.frame(주소 = "강남구 역삼동 1")
  res <- brhub(df, type = c("title", "floor"), service_key = "K",
               verbose = FALSE)
  expect_named(res, c("title", "floor"))
  expect_equal(nrow(res$title), 1L)
  expect_equal(attr(res$floor, "type"), "floor")
})

test_that("repeated identical API errors abort the batch", {
  withr::local_options(BRHub.molit.retries = 0L)
  calls <- 0L
  err <- paste0(
    '<?xml version="1.0"?><OpenAPI_ServiceResponse><cmmMsgHeader>',
    "<errMsg>HTTP_ERROR</errMsg><returnAuthMsg>x</returnAuthMsg>",
    "<returnReasonCode>04</returnReasonCode>",
    "</cmmMsgHeader></OpenAPI_ServiceResponse>")
  testthat::local_mocked_bindings(
    req_perform = function(req, ...) {
      calls <<- calls + 1L
      .r200(err)
    },
    .package = "httr2")
  df <- data.frame(주소 = sprintf("강남구 역삼동 %d", 1:10))
  expect_warning(
    out <- brhub_bind(df, service_key = "K", max_consecutive_fail = 3,
                      verbose = FALSE),
    "3회 연속")
  expect_equal(calls, 3L)
  expect_true(attr(out, "aborted"))
  expect_equal(sum(out$brhub_status == "error"), 3L)
  expect_equal(sum(out$brhub_status == "skipped"), 7L)
  expect_equal(nrow(out), 10L)
})

test_that(".parse_address ignores text after the lot number", {
  a <- .parse_address("서울특별시 강남구 역삼동 736-2번지 성홍타워 3층 (역삼동)")
  expect_equal(c(a$sigungu_cd, a$bjdong_cd, a$bun, a$ji),
               c("11680", "10100", "736", "2"))
})
