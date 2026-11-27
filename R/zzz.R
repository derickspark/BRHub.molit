# 패키지 전용 환경 (캐시 등)
.pkg_env <- new.env(parent = emptyenv())

`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (length(a) == 1L && is.na(a)) return(b)
  a
}

# library(BRHub.molit) 시 사용법 안내.
# suppressPackageStartupMessages() 로 끌 수 있다.
.onAttach <- function(libname, pkgname) {
  packageStartupMessage(paste(
    "# 1) 공공데이터포털 인증키 등록 (세션 단위)",
    "brhub_set_key(\"MY_PUBLIC_DATA_PORTAL_KEY\")",
    "",
    "# 2) 주소로 건축물대장 조회",
    "out <- brhub_bind()                            # 선택창: 데이터프레임·종류·옵션 입력",
    "out <- brhub_bind(df, address = \"주소\")        # 데이터프레임에 대장 붙이기",
    "df <- brhub()                                  # 메뉴로 종류·주소 입력",
    "df <- brhub_title(\"서울 강남구 역삼동 736\")     # 표제부",
    "df <- brhub_floor(\"서울 강남구 역삼동 736\")     # 층별개요",
    "brhub_types()                                  # 조회 가능한 10개 종류",
    sep = "\n"
  ))
}
