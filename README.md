# BRHub.molit

> 국토교통부 건축HUB **건축물대장** 다운로더 (R 패키지)

공공데이터포털의 [국토교통부_건축HUB_건축물대장정보 서비스](https://www.data.go.kr/data/15134735/openapi.do)
(`https://apis.data.go.kr/1613000/BldRgstHubService`) 를 호출해 건축물대장을
`tibble` 로 받아 옵니다. 지번 주소만 적으면 시군구·법정동 코드와 번지를
알아서 찾아 줍니다.

## 설치

```r
# install.packages("devtools")
devtools::install_github("derickspark/BRHub.molit")
library(BRHub.molit)
```

## 준비: 인증키

공공데이터포털에서 **건축HUB_건축물대장정보 서비스** 활용신청을 한 뒤
발급받은 키를 등록합니다. Encoding / Decoding 키 어느 쪽이든 됩니다.

```r
brhub_set_key("MY_PUBLIC_DATA_PORTAL_KEY")
```

영속화하려면 `~/.Renviron` 에 `BRHUB_MOLIT_KEY=...` 줄을 추가합니다.
`BRHUB_MOLIT_KEY` 가 없으면 `rtdown.molit` 의 `RTDOWN_MOLIT_KEY` 를
대신 사용합니다 (같은 포털 키).

## 빠른 시작

```r
df <- brhub_title("서울 강남구 역삼동 736")     # 표제부
df <- brhub_floor("서울 강남구 역삼동 736")     # 층별개요
df <- brhub_jijigu("강남구 대치동 316")         # 지역지구구역

df <- brhub()                                  # 메뉴로 종류·주소 입력

out <- brhub_bind(my_df, address = "주소")      # 데이터프레임에 대장 붙이기
```

## 데이터프레임에 건축물대장 붙이기

주소 열이 있는 데이터프레임을 넣으면, 주소마다 대장을 조회해 원래 행
옆에 붙인 하나의 `tibble` 을 돌려줍니다.

```r
df <- data.frame(
  이름 = c("A", "B", "C"),
  주소 = c("서울 강남구 역삼동 736",
          "서울특별시 강남구 대치동 316번지",
          "서울 강남구 역삼동 736-0 성홍타워 3층")
)

out <- brhub_bind(df)                          # 표제부 (기본)
out <- brhub_bind(df, type = "recap_title")    # 총괄표제부
out <- brhub_bind(df, address = "주소", type = c("title", "jijigu"))  # 종류별 리스트
```

### 선택창으로 입력하기

인자 없이 실행하면 필요한 것을 차례로 묻습니다.

```r
my_df <- read.csv("주소목록.csv")   # 주소가 담긴 자료를 먼저 불러 둔다
out <- brhub_bind()
```

```
── [ 1 / 6 ] 주소가 담긴 데이터프레임 ──
   1: my_df  (120행 × 3열, 주소 열: 주소)
데이터프레임을 선택하세요 (1-1, 0=취소): 1
── [ 2 / 6 ] 건축물대장 종류 ──
   1: 표제부  (title)
   2: 총괄표제부  (recap_title)
   ...
  10: 지역지구구역  (jijigu)
종류를 선택하세요 (1-10, 여러 개는 쉼표 예: 1,10, 0=취소): 1
── [ 3 / 6 ] 주소 열 ──
── [ 4 / 6 ] 결과 없는 행 ──
── [ 5 / 6 ] 번지 없는 주소 ──
── [ 6 / 6 ] 주소당 최대 건수 ──
── 조회 계획 ──
진행할까요? (Y/n):
```

* 종류는 `1,10` 처럼 쉼표로 여러 개를 고를 수 있고, 그러면 종류별 표가
  리스트로 나옵니다.
* 주소 열·옵션은 Enter 만 누르면 기본값을 씁니다.
* `brhub_bind(type = "title")` 처럼 미리 준 항목은 묻지 않습니다.
* `brhub_bind(my_df)` 처럼 데이터프레임을 직접 주면 선택창 없이 기본값으로
  바로 실행합니다.

### 동작 방식

* **주소 열** — `주소`, `지번주소`, `소재지`, `address`, `addr` 등의 이름은
  자동으로 찾습니다. 다른 이름이면 `address = "열이름"` 으로 지정합니다.
* **같은 주소는 한 번만 조회**합니다.
* **한 주소에 대장이 여러 건**이면 (한 필지에 여러 동, 층별개요 등) 원래
  행이 그 수만큼 반복됩니다.
* **결과가 없거나 실패한 행**도 대장 열이 `NA` 인 채로 남습니다
  (`keep_empty = FALSE` 면 뺌).
* 번지 뒤의 건물명·층·괄호 설명은 무시합니다. **도로명 주소는 지원하지
  않습니다.**
* 대장 열 이름이 원래 열과 겹치면 뒤에 `_br` 이 붙습니다.

결과에는 상태 열 3개가 붙습니다.

| 열 | 내용 |
| --- | --- |
| `brhub_status` | `ok` / `no_data` (0건) / `bad_address` (주소 해석 실패) / `error` (API 오류) / `skipped` (중단 후 미조회) |
| `brhub_message` | 실패 사유 |
| `brhub_n` | 그 주소에서 받은 대장 건수 |

```r
attr(out, "summary")                 # 상태별 주소 수
subset(out, brhub_status != "ok")    # 실패한 행 확인
```

번지가 없는 주소는 동 전체를 받아 오게 되므로 기본으로 조회하지 않습니다
(`require_lot = FALSE` 로 해제). 주소 하나당 최대 1,000건까지 받고
(`max_rows`), 같은 API 오류가 5회 연속되면 호출 한도를 아끼기 위해 남은
조회를 중단합니다 (`max_consecutive_fail`).

## 조회 가능한 10종

| 함수 | `type` | 대장 종류 | API 오퍼레이션 |
| --- | --- | --- | --- |
| `brhub_title()` | `title` | 표제부 | `getBrTitleInfo` |
| `brhub_recap_title()` | `recap_title` | 총괄표제부 | `getBrRecapTitleInfo` |
| `brhub_basis()` | `basis` | 기본개요 | `getBrBasisOulnInfo` |
| `brhub_floor()` | `floor` | 층별개요 | `getBrFlrOulnInfo` |
| `brhub_atch_jibun()` | `atch_jibun` | 부속지번 | `getBrAtchJibunInfo` |
| `brhub_expos_area()` | `expos_area` | 전유공용면적 | `getBrExposPubuseAreaInfo` |
| `brhub_wclf()` | `wclf` | 오수정화시설 | `getBrWclfInfo` |
| `brhub_hsprc()` | `hsprc` | 주택가격 | `getBrHsprcInfo` |
| `brhub_expos()` | `expos` | 전유부 | `getBrExposInfo` |
| `brhub_jijigu()` | `jijigu` | 지역지구구역 | `getBrJijiguInfo` |

`brhub_get(type, ...)` 은 `type` 을 문자열로 받는 공통 함수이고,
`brhub_types()` 는 위 표를 `tibble` 로 돌려줍니다.

## 위치 지정

**주소로** — 지번 주소를 그대로 적습니다 (도로명 주소는 지원하지 않음).

```r
brhub_title("강남구 역삼동 736")         # 본번만
brhub_title("강남구 역삼동 736-1")       # 본번-부번
brhub_title("양평군 양평읍 양근리 산 12") # 산 번지
brhub_title("강남구 역삼동")             # 번지 생략 = 동 전체
```

동 이름이 여러 곳에 있으면 (`"신당동 100"`) 후보를 보여 주며 멈춥니다.
시·군·구를 함께 적어 주세요.

**코드로** — 시군구코드(5자리) + 법정동코드(5자리) 를 직접 줍니다.

```r
brhub_find_region("강남구 역삼동")
#>   sigungu_cd bjdong_cd name
#> 1 11680      10100     서울특별시 강남구 역삼동

brhub_title(sigungu_cd = "11680", bjdong_cd = "10100", bun = 736, ji = 0)
```

번지는 자동으로 4자리(`0736`, `0000`) 로 채워 보냅니다.
`plat_gb_cd` 는 `"0"` 대지 / `"1"` 산 / `"2"` 블록,
`start_date` / `end_date` (YYYYMMDD) 로 생성일자 범위를 좁힐 수 있습니다.

## 건수가 많을 때

서버는 한 번에 100건까지만 주므로 패키지가 페이지를 자동으로 넘깁니다.
대단지의 전유부·주택가격이나 동 전체 조회는 수만 건이 될 수 있어,
기본으로 **10,000건 (100회 호출)** 까지만 받고 경고합니다.

```r
df <- brhub_hsprc("강남구 대치동 316")                  # 10,000건 + 경고
df <- brhub_hsprc("강남구 대치동 316", max_rows = Inf)  # 전부
attr(df, "total_count")                                # 서버의 전체 건수
```

## 반환값

API 응답 항목을 snake_case 로 바꾼 컬럼의 `tibble` 입니다
(`platPlc` → `plat_plc`, `mgmBldrgstPk` → `mgm_bldrgst_pk`).

* 면적·비율·개수 항목 (`tot_area`, `bc_rat`, `hhld_cnt`, `heit`, `hsprc`
  등) 은 숫자
* 코드·번지·날짜·관리번호 (`sigungu_cd`, `bun`, `use_apr_day`,
  `mgm_bldrgst_pk` 등) 는 앞자리 0 을 지키기 위해 문자

## 오류가 날 때

| 메시지 | 뜻 |
| --- | --- |
| `HTTP 403, 코드=30` | 키가 틀렸거나 이 서비스 활용신청이 안 됨 |
| `코드=22` | 일일 호출 한도 초과 |
| `코드=04` | 제공기관 서버 오류 — 잠시 후 재시도 |

## 테스트

```r
devtools::test()
```

## 라이선스

MIT © 2026 Derick S. Park
