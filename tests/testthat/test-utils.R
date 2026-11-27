test_that(".to_snake converts camelCase", {
  expect_equal(.to_snake(c("platPlc", "mgmBldrgstPk", "bun", "naMainBun")),
               c("plat_plc", "mgm_bldrgst_pk", "bun", "na_main_bun"))
})

test_that(".pad4 pads and validates", {
  expect_equal(.pad4(736), "0736")
  expect_equal(.pad4("0"), "0000")
  expect_null(.pad4(NULL))
  expect_null(.pad4(""))
  expect_error(.pad4("12345"), "1~4자리")
  expect_error(.pad4("7a"), "1~4자리")
})

test_that(".rows_to_tibble types: areas numeric, codes character", {
  rows <- list(
    c(sigunguCd = "11680", bun = "0736", totArea = "5466.74",
      hhldCnt = "0", useAprDay = "19920616", heit = ""),
    c(sigunguCd = "11680", bun = "0001", totArea = "1,000.5",
      hhldCnt = "12", useAprDay = "", extraTag = "x")
  )
  df <- .rows_to_tibble(rows)
  expect_equal(names(df), c("sigungu_cd", "bun", "tot_area", "hhld_cnt",
                            "use_apr_day", "heit", "extra_tag"))
  expect_type(df$bun, "character")
  expect_equal(df$bun, c("0736", "0001"))
  expect_equal(df$tot_area, c(5466.74, 1000.5))
  expect_equal(df$hhld_cnt, c(0, 12))
  expect_true(is.na(df$heit[1]))
  expect_equal(df$extra_tag, c("", "x"))
  expect_equal(nrow(.rows_to_tibble(list())), 0L)
})

test_that(".check_date8 accepts YYYYMMDD and YYYY-MM-DD", {
  expect_equal(.check_date8("2026-01-31", "d"), "20260131")
  expect_null(.check_date8(NULL, "d"))
  expect_error(.check_date8("202601", "d"), "YYYYMMDD")
})
