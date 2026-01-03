# 식단 플래너 Shiny 앱

## 1. 프로젝트 개요
이 앱은 월(Month) 캘린더에서 레시피를 드래그 앤 드롭으로 배치하고, 선택한 날짜 범위의 평균 섭취량을 가족 구성원별 권장량과 비교해 보여주는 Shiny 기반 식단 플래너입니다. 가족 구성원의 성별/나이/키/체중/질병 정보를 입력해 일일 권장 영양소를 계산하고, 질병 규칙으로 보정된 기준을 시각화해 건강 관리에 필요한 판단을 돕습니다.

## 2. 주요 기능 요약
- 캘린더 기반 식단 계획 (월 뷰)
- 레시피 드래그 앤 드롭 / 이벤트 이동 / 기간 리사이즈
- 가족 구성원 CRUD 및 활동 수준 입력 + BMI/비만도 표시
- 질병 코드 기반 권장량 보정 규칙 적용
- 평균 섭취량 vs 권장량 비교 그래프 및 표 (권장량 100% 기준, 절대량 주석 표시)
- 카테고리 기반 레시피 고급 검색

## 3. 폴더 구조
```
menuapp/
  app.R
  README.md
  data/
    ingredients_nutrition.csv
    recipes_long.csv (또는 recipes.csv)
    disease_nutrition_rules.csv
    cooking_method_loss.csv
    recipes_db.json / recipes_db.xml (선택)
    family_members.csv (선택)
```

## 4. CSV 파일별 컬럼 설명

### 4.1 ingredients_nutrition.csv (재료 영양소, 100g 기준)
- ingredient_id: 재료 ID (문자/숫자)
- ingredient_name: 재료 이름
- kcal_100g: 열량 (kcal)
- protein_g_100g: 단백질 (g)
- fat_g_100g: 지방 (g)
- carbs_g_100g: 탄수화물 (g)
- fiber_g_100g: 식이섬유 (g)
- sodium_mg_100g: 나트륨 (mg)
- potassium_mg_100g: 칼륨 (mg)
- phosphorus_mg_100g: 인 (mg)
- (추가 영양소 컬럼이 있으면 무시되지 않고 그대로 유지됨)

### 4.2 recipes_long.csv (레시피, long format, 1인분 기준)
- recipe_id: 레시피 ID
- recipe_name: 레시피 이름
- serving_size: 1인분 기준 수량 (없으면 1로 처리)
- ingredient_id: 재료 ID (ingredients_nutrition.csv와 매칭)
- amount_g: 재료 사용량 (g)
- instructions: 조리 방법/설명
- category1: 재료/단백질 타입 카테고리(선택, 없으면 미분류)
- category2: 요리 스타일/국가 카테고리(선택, 없으면 미분류)

### 4.3 disease_nutrition_rules.csv (질병별 권장량 보정 규칙)
- disease_code: 질병 코드 (예: CKD4, DM2, HTN)
- nutrient_key: 영양소 키 (kcal, protein_g, sodium_mg 등)
- rule_type: 규칙 유형 (set, multiply, add, min, max, range)
- value: 규칙 값 (numeric)
- value2: range 상한/하한용 보조 값 (선택)
- note: 규칙 설명 (선택)

규칙 해석:
- set: 권장량을 value로 고정
- multiply: 권장량 * value
- add: 권장량 + value
- min: 권장량의 하한 적용
- max: 권장량의 상한 적용
- range: [value, value2] 구간으로 클리핑

적용 순서: set → multiply/add → range → min/max

### 4.4 cooking_method_loss.csv (조리 손실률)
- method: 조리법 (raw, boil, steam, grill, fry 등)
- nutrient_key: 영양소 키 (kcal, carbs_g, protein_g, vitamin_c 등)
- loss_rate: 손실률 (0.3 = 30% 감소, -0.1 = 10% 증가)
- note: 설명 (선택)

규칙:
- nutrient_key=\"all\" 행은 해당 method의 기본 손실률로 사용
- 개별 nutrient_key 규칙이 있으면 우선 적용
- 적용 수식: adjusted = raw * (1 - loss_rate)

### 4.5 family_members.csv (선택, 앱 내 저장용)
- member_id, name, sex, age, height_cm, weight_kg, diseases, activity_level

## 5. 실행 방법
필요 패키지:
- shiny, bslib, dplyr, tidyr, readr, stringr, lubridate, ggplot2, DT
- openxlsx (XLSX 저장/불러오기)
- jsonlite, xml2 (레시피 DB JSON/XML 관리)

설치 예시:
```r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "readr", "stringr",
  "lubridate", "ggplot2", "DT",
  "openxlsx", "jsonlite", "xml2"
))
```

실행:
```r
shiny::runApp("/home/sfzer/menuapp")
```

## 6. 사용 방법 (사용자 관점)
- 가족 구성원 추가: "가족(Family)" 탭에서 이름/성별/나이/키/체중을 입력하고 추가
- BMI/비만도 확인: 가족 구성원 목록에서 BMI와 비만도 분류 확인
- 질병 선택: 구성원 입력 폼에서 질병 코드를 복수 선택
- 레시피 검색/드래그: "캘린더(Planner)" 탭 좌측 검색 후 카드 드래그
- 고급 검색: category1/category2 필터로 레시피 분류
- 캘린더 기간 늘리기: 생성된 이벤트 가장자리 핸들을 드래그하여 날짜 범위 조정
- 날짜 선택 후 그래프 확인: 캘린더에서 날짜 또는 범위를 드래그 선택하면 하단 그래프 갱신

## 7. 영양 계산 로직 개요
- 레시피 → 재료 매칭 → 재료 100g 기준 영양소를 amount_g로 환산해 1인분 영양 계산
- 조리 손실 적용: cooking_method_loss.csv를 기반으로 1인분 영양을 보정 (섭취량 actual에만 적용)
- 이벤트가 여러 날일 경우: 각 날짜에 1인분씩 분배
- 선택 기간 평균 섭취량: 기간 합계 / 기간 일수
- 질병 규칙 적용 순서: set → multiply/add → range → min/max
- 그래프: 권장량을 100% 기준으로 고정하고 섭취량은 %로 표현
- 그래프 주석: 권장량 수치와 섭취 절대량을 각 영양소 행에 표시
주의: 손실률은 평균 추정치이며 실제 조리 환경에 따라 달라질 수 있습니다.

## 8. 그래프/표 렌더링 및 디버그 모드
그래프는 ggplot2 기반 `renderPlot()` + `plotOutput()`으로 렌더링하며, 표는 DT `renderDT()` + `DTOutput()` 조합을 사용합니다. 데이터가 없거나 권장량이 비어 있으면 안내 문구를 표시해 오류가 발생하지 않도록 처리했습니다.

디버그가 필요할 때는 Planner 탭의 \"디버그 표시\" 체크박스를 켜면 선택 범위, 이벤트 ID, actual/recommended 데이터의 구조와 head가 출력됩니다.

## 9. 조리 손실률 기능
조리 손실률은 `cooking_method_loss.csv`에서 로드하며, `method + nutrient_key` 조합이 있으면 해당 손실률을 우선 적용합니다. `nutrient_key="all"` 규칙은 해당 조리법의 기본 손실률로 적용됩니다. 손실률은 `adjusted = raw * (1 - loss_rate)` 수식으로 반영되며, 음수 손실률은 흡수/증가로 처리됩니다.  
이 보정은 **섭취량(actual)** 계산에만 적용되며, **권장량(recommended)**에는 적용되지 않습니다. 손실률은 평균 추정치이므로 실제 조리 조건에 따라 달라질 수 있습니다.

## 10. XLSX 저장/불러오기
- \"식단 XLSX 저장\": 현재 캘린더 이벤트 전체를 `events` 시트로 내보냅니다.  
- \"식단 XLSX 불러오기\": 선택한 XLSX의 `events` 시트를 읽어 캘린더를 복원합니다.  
- \"덮어쓰기 저장\": 브라우저 제한으로 동일 파일명으로 재다운로드하는 방식으로 동작합니다.
- events 시트 컬럼: event_id, recipe_id, recipe_name, start_date, end_date, cooking_method, notes

## 11. 재료 집계(월별)
재료 집계 탭에서 월을 선택하면 해당 월에 포함된 이벤트를 일 단위로 펼쳐 1인분 기준 재료 사용량(g)을 합산합니다. \"XLSX로 다른 이름 저장\" 버튼으로 집계 결과를 다운로드할 수 있습니다.

## 12. 레시피 DB(JSON/XML)
레시피 DB 탭에서 JSON 또는 XML 파일을 로드하고, 레시피를 검색/편집/저장할 수 있습니다. `recipe_name`은 Planner 카드의 이름과 동일한 키로 사용됩니다. \"DB 저장\"은 JSON 파일 다운로드로 제공됩니다.

### 레시피 DB 재료 자동 불러오기 규칙
- JSON/XML 레시피 DB에 재료가 있으면 그 값을 우선 표시합니다.
- 재료가 없으면 `recipes_long.csv`(또는 recipes.csv의 long 구조)에서 `recipe_name`으로 조회하여 표시합니다.
- 둘 다 없으면 \"재료 없음\" 단일 행을 표시합니다.
- 재료를 편집/추가/삭제하면 JSON/XML에만 저장되며 CSV는 변경하지 않습니다.
- 기존 식단/영양 계산에는 계속 `recipes_long.csv`를 사용합니다.

### 레시피 DB 탭 변경 사항
- 저장 형식은 JSON으로 고정되며, \"DB 저장\" 버튼만 제공합니다.
- 재료 목록 하단의 \"저장(재료→CSV)\" 버튼으로 `data/recipes_long.csv`에 재료 목록을 갱신합니다.

### 기본 제공 mock 레시피
- 앱 최초 실행 시 `data/recipes_db.json`이 없으면 RECIPE 001/RECIPE 002 예시 레시피가 자동 생성됩니다.
- 예시 레시피는 테스트/구조 이해용이며 자유롭게 수정/삭제할 수 있습니다.
- `recipes.csv`/`recipes_long.csv`와는 별도의 관리 대상입니다.

## 13. 끼니(meal_slot) 기능
- 기본값은 점심|저녁(×2)이며, 새 이벤트에는 자동으로 적용됩니다.
- 캘린더 이벤트를 클릭하면 modal에서 끼니 조합(아침/점심/저녁)을 변경할 수 있습니다.
- 섭취량 계산은 1회 제공량 × 끼니 수(배수)로 반영됩니다.
- 끼니 조합에 따라 이벤트 색상이 고정된 단색으로 표시됩니다.
- “복제하여 아침 추가” 버튼을 누르면 동일 기간으로 아침 슬롯 이벤트가 하나 더 생성됩니다.

## 14. 레시피 고급 검색(카테고리)
- `recipes_long.csv`에 `category1`, `category2` 컬럼을 추가할 수 있으며, 없거나 비어 있으면 \"미분류\"로 처리합니다.
- 좌측 레시피 검색 영역에서 category1/category2를 선택해 교집합 조건으로 필터링합니다.
- 검색 결과는 스크롤 가능한 목록으로 여러 레시피를 확인할 수 있습니다.

## 15. 확장 아이디어 (선택)
- DB 저장 (PostgreSQL, SQLite 등)
- 사용자 로그인/권한 관리
- 개인별 식단 분리 및 공유
- 주/년 단위 분석 대시보드
- CKD/당뇨 전용 모드 UI
