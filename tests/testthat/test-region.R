test_that("brhub_find_region finds 강남구 역삼동", {
  r <- brhub_find_region("강남구 역삼동")
  expect_equal(nrow(r), 1L)
  expect_equal(r$sigungu_cd, "11680")
  expect_equal(r$bjdong_cd, "10100")
})

test_that(".parse_address splits region and lot", {
  a <- .parse_address("서울 강남구 역삼동 736")
  expect_equal(a$sigungu_cd, "11680")
  expect_equal(a$bjdong_cd, "10100")
  expect_equal(a$bun, "736")
  expect_equal(a$ji, "0")
  expect_equal(a$plat_gb_cd, "0")

  b <- .parse_address("강남구 역삼동 736-12번지")
  expect_equal(c(b$bun, b$ji), c("736", "12"))

  d <- .parse_address("강남구 역삼동")
  expect_null(d$bun)
  expect_null(d$plat_gb_cd)
})

test_that(".parse_address handles 산 번지", {
  a <- .parse_address("강남구 역삼동 산 12-3")
  expect_equal(c(a$bun, a$ji, a$plat_gb_cd), c("12", "3", "1"))
  b <- .parse_address("강남구 역삼동 산12")
  expect_equal(c(b$bun, b$ji, b$plat_gb_cd), c("12", "0", "1"))
})

test_that("ambiguous or unknown region → error", {
  expect_error(.parse_address("신당동 100"), "시·군·구를 함께")
  expect_error(.parse_address("없는동 1"), "일치하는 법정동이 없습니다")
  expect_error(.parse_address("736"), "이름이 필요")
})
