library(shiny)
library(tidyverse)
library(bslib)
library(scales)

raw_data <- read_csv("death-rates-disaster-gdp.csv")

dim(raw_data)
names(raw_data)
head(raw_data)
glimpse(raw_data)

colSums(is.na(raw_data))

range(raw_data$Year)


data <- raw_data %>%
  rename(
    country = Entity,
    code = Code,
    year = Year,
    death_rate = `Deaths per 100,000`,
    gdp = `GDP per capita`,
    region = `World region according to OWID`
  )

names(data)
head(data)


# 7. EDA용 데이터 생성
eda_data <- data %>%
  filter(!is.na(death_rate))

# 8. GDP와 사망률 관계 분석용 데이터 생성
analysis_data <- data %>%
  filter(
    !is.na(death_rate),
    !is.na(gdp),
    gdp > 0,
    grepl("^[A-Z]{3}$", code)
  )

# 데이터 크기 확인
dim(eda_data)
dim(analysis_data)

# 분석용 데이터 연도 범위 확인
range(analysis_data$year)

eda_summary <- eda_data %>%
  summarise(
    n = n(),
    mean = mean(death_rate),
    median = median(death_rate),
    min = min(death_rate),
    max = max(death_rate),
    sd = sd(death_rate)
  )

print(eda_summary)


# 10. 지역별 사망률 비교
region_summary <- eda_data %>%
  filter(!is.na(region)) %>%
  group_by(region) %>%
  summarise(
    n = n(),
    mean_death = mean(death_rate),
    median_death = median(death_rate),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_death))

print(region_summary)


# 11. GDP 수준에 따라 3개 집단으로 분류
analysis_data <- analysis_data %>%
  mutate(
    gdp_group = ntile(gdp, 3),
    gdp_group = factor(
      gdp_group,
      levels = c(1, 2, 3),
      labels = c("Low GDP", "Middle GDP", "High GDP")
    )
  )

# 12. GDP 집단별 사망률 비교
gdp_summary <- analysis_data %>%
  group_by(gdp_group) %>%
  summarise(
    n = n(),
    min_gdp = min(gdp),
    max_gdp = max(gdp),
    mean_death = mean(death_rate),
    median_death = median(death_rate),
    .groups = "drop"
  )

print(gdp_summary)

# 13. 스피어만 상관계수 계산
spearman_corr <- cor(
  analysis_data$gdp,
  analysis_data$death_rate,
  method = "spearman"
)

print(spearman_corr)



# ==========================================
# 14. Shiny App - User Interface
# ==========================================


# ==========================================
# 그래프 공통 디자인 설정
# ==========================================

app_theme <- function() {
  
  theme_minimal(
    base_size = 14,
    base_family = "sans"
  ) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 16,
        color = "#24476A"
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = "#666666"
      ),
      
      axis.title = element_text(
        face = "bold",
        size = 12
      ),
      
      axis.text = element_text(
        size = 11,
        color = "#444444"
      ),
      
      panel.grid.minor = element_blank(),
      
      legend.position = "bottom",
      
      plot.caption = element_text(
        size = 10,
        color = "#777777"
      )
    )
}

# ==========================================
# Shiny App - 전체 화면 디자인
# ==========================================

app_css <- "
  body {
    background-color: #F4F7FA;
    color: #263747;
    font-family: 'Malgun Gothic', Arial, sans-serif;
    font-size: 15px;
    line-height: 1.8;
  }

  /* 상단 메뉴 */

  .navbar {
    background-color: #24476A !important;
    padding: 12px 20px;
    box-shadow: 0 3px 8px rgba(0,0,0,0.10);
  }

  .navbar-brand {
    color: #FFFFFF !important;
    font-weight: 700;
    font-size: 21px;
  }

  .navbar .nav-link {
    color: #DCE7F0 !important;
    font-weight: 500;
    padding: 10px 18px !important;
    border-radius: 6px;
  }

  .navbar .nav-link.active {
    color: #FFFFFF !important;
    background-color: rgba(255,255,255,0.15);
  }

  .navbar .nav-link:hover {
    color: #FFFFFF !important;
    background-color: rgba(255,255,255,0.08);
  }

  /* 제목 디자인 */

  h1 {
    color: #24476A;
    font-size: 32px;
    font-weight: 700;
    margin-top: 25px;
    margin-bottom: 20px;
  }

  h2 {
    color: #24476A;
    font-size: 27px;
    font-weight: 700;
    margin-top: 20px;
    margin-bottom: 18px;
  }

  h3 {
    color: #24476A;
    font-size: 21px;
    font-weight: 700;
    margin-top: 25px;
    margin-bottom: 15px;
  }

  h4 {
    color: #24476A;
    font-size: 17px;
    font-weight: 600;
    margin-bottom: 12px;
  }

  /* 카드 및 사이드바 */

  .well {
    background-color: #FFFFFF;
    border: 1px solid #E0E6ED;
    border-radius: 12px;
    padding: 24px;
    box-shadow: 0 3px 10px rgba(36,71,106,0.06);
    margin-bottom: 20px;
  }

  .well h2 {
    color: #298778;
    font-size: 32px;
    margin-top: 12px;
    margin-bottom: 12px;
  }

  .well p {
    margin-bottom: 8px;
  }

  /* 입력 기능 */

  .control-label {
    color: #24476A;
    font-weight: 600;
    margin-bottom: 8px;
  }

  .form-control {
    border-radius: 6px;
    border-color: #D6DFE8;
  }

  .shiny-input-container {
    margin-bottom: 20px;
  }

  .help-block, .form-text {
    color: #667788;
    font-size: 13px;
    line-height: 1.6;
  }

  /* 슬라이더 */

  .irs-bar {
    background: #298778 !important;
    border-color: #298778 !important;
  }

  .irs-from, .irs-to, .irs-single {
    background: #24476A !important;
  }

  /* 그래프 영역 */

  .shiny-plot-output {
    background-color: #FFFFFF;
    border: 1px solid #E0E6ED;
    border-radius: 12px;
    padding: 15px;
    box-shadow: 0 3px 10px rgba(36,71,106,0.05);
    margin-bottom: 25px;
  }

  /* 데이터 표 */

  .table {
    background-color: #FFFFFF;
    border-color: #E0E6ED;
    margin-top: 15px;
    margin-bottom: 20px;
  }

  .table thead th {
    background-color: #24476A !important;
    color: #FFFFFF !important;
    font-weight: 600;
    padding: 12px;
  }

  .table td {
    padding: 10px 12px;
    vertical-align: middle;
  }

  /* 텍스트 출력 */

  pre {
    background-color: #FFFFFF;
    border: 1px solid #E0E6ED;
    border-radius: 8px;
    color: #24476A;
    padding: 15px;
  }

  /* 구분선 */

  hr {
    border-top: 1px solid #DCE3EB;
    margin-top: 30px;
    margin-bottom: 30px;
  }

  /* 본문 목록 */

  li {
    margin-bottom: 8px;
  }

  /* 데이터 부족 안내 */

  .shiny-output-error-validation {
    color: #8A641F;
    font-weight: 500;
    padding: 15px;
  }

  /* 작은 화면 대응 */

  @media (max-width: 768px) {
    .navbar-brand {
      font-size: 17px;
    }

    h1 {
      font-size: 25px;
    }

    h2 {
      font-size: 22px;
    }

    h3 {
      font-size: 18px;
    }

    .well {
      padding: 16px;
    }
  }
"

ui <- navbarPage(
  
  title = "Disaster & Economy Explorer",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#24476A"
  ),
  
  header = tags$head(
    tags$style(HTML(app_css))
  ),
  
  # TAB 1. 데이터 소개
  tabPanel(
    "About Data",
    
    h1("자연재해 사망률과 경제 수준의 관계"),
    
    p("자연재해 사망률과 1인당 GDP의 관계를
       직접 탐색할 수 있는 데이터 분석 앱입니다."),
    
    hr(),
    
    h3("1. 데이터 소개"),
    
    p(strong("데이터 이름: "),
      "Death rates from disasters vs. GDP per capita"),
    
    p(strong("데이터 출처: "),
      "Our World in Data (OWID)"),
    
    p(strong("관측 단위: "),
      "국가 또는 지역의 특정 연도별 관측값"),
    
    p(strong("원본 데이터 기간: "),
      "1900~2026년"),
    
    p(strong("최종 GDP 분석 기간: "),
      "1990~2025년"),
    
    tags$a(
      href = "https://ourworldindata.org/",
      target = "_blank",
      "Our World in Data 홈페이지"
    ),
    
    hr(),
    
    h3("2. 데이터 구성"),
    
    fluidRow(
      
      column(
        4,
        wellPanel(
          h4("원본 데이터"),
          h2("11,165"),
          p("전체 관측값")
        )
      ),
      
      column(
        4,
        wellPanel(
          h4("EDA 데이터"),
          h2("7,615"),
          p("사망률 자료가 존재하는 관측값")
        )
      ),
      
      column(
        4,
        wellPanel(
          h4("GDP 분석 데이터"),
          h2("3,679"),
          p("최종 관계 분석 관측값")
        )
      )
    ),
    
    hr(),
    
    p(
      "EDA 데이터에는 개별 국가와 집계 지역의 자료가
   포함되어 있습니다. GDP 관계 분석 및 연도별
   추세 분석에는 영문 대문자 3자리 국가 코드가
   있는 자료를 사용합니다."
    ),
    
    h3("3. 주요 변수"),
    
    tableOutput("variable_table"),
    
    hr(),
    
    h3("4. 핵심 분석 질문"),
    
    wellPanel(
      h4("1인당 GDP 수준이 높은 국가일수록
          자연재해 사망률이 낮게 나타날까?"),
      
      p("지역과 연도 등 다양한 조건을 변경하면서
         경제 수준과 자연재해 사망률의 관계를
         직접 확인할 수 있습니다.")
    ),
    
    hr(),
    
    h3("5. 앱 이용 방법"),
    
    tags$ol(
      tags$li("Explore Data에서 데이터의 분포와
              지역별 차이, 연도별 추세를 확인합니다."),
      
      tags$li("My Analysis에서 GDP 수준에 따른
              자연재해 사망률의 차이를 분석합니다."),
      
      tags$li("Key Findings에서 주요 분석 결과와
              해석 및 한계점을 확인합니다.")
    )
  ),
  
  # TAB 2. 탐색적 데이터 분석
  tabPanel(
    "Explore Data",
    
    h2("탐색적 데이터 분석"),
    
    p("지역, 국가, 연도 등의 조건을 변경하여
     자연재해 사망률을 직접 탐색해 보세요."),
    
    sidebarLayout(
      
      # 왼쪽: 사용자 선택 기능
      sidebarPanel(
        
        width = 3,
        
        h4("탐색 조건"),
        
        selectInput(
          inputId = "eda_region",
          label = "세계 지역 선택",
          choices = c(
            "전체 지역" = "All",
            sort(unique(na.omit(eda_data$region)))
          ),
          selected = "All"
        ),
        
        selectInput(
          inputId = "eda_country",
          label = "국가 또는 지역 선택",
          choices = c(
            "전체" = "All",
            sort(unique(eda_data$country))
          ),
          selected = "All"
        ),
        
        sliderInput(
          inputId = "eda_year",
          label = "연도 범위 선택",
          min = min(eda_data$year),
          max = max(eda_data$year),
          value = range(eda_data$year),
          step = 1,
          sep = ""
        ),
        
        radioButtons(
          inputId = "eda_stat",
          label = "비교 통계량 선택",
          choices = c(
            "평균" = "mean",
            "중앙값" = "median"
          ),
          selected = "mean"
        ),
        
        sliderInput(
          inputId = "eda_limit",
          label = "사망률 표시 상한",
          min = 1,
          max = 100,
          value = 10,
          step = 1
        ),
        
        helpText(
          "표시 상한은 분포 그래프의 화면 범위만
         변경하며 통계량 계산에는 영향을 주지 않습니다."
        )
      ),
      
      # 오른쪽: 분석 결과
      mainPanel(
        
        width = 9,
        
        h3("현재 선택된 데이터"),
        
        verbatimTextOutput("eda_count"),
        
        tableOutput("eda_stats"),
        
        hr(),
        
        h3("Graph 1. 자연재해 사망률 분포"),
        
        plotOutput("distribution_plot", height = "400px"),
        
        hr(),
        
        h3("Graph 2. 지역별 자연재해 사망률 비교"),
        
        plotOutput("region_plot", height = "400px"),
        
        hr(),
        
        h3("Graph 3. 연도별 자연재해 사망률 추세"),
        
        plotOutput("trend_plot", height = "400px")
      )
    )
  ),
  
  # TAB 3. 핵심 분석 질문
  tabPanel(
    "My Analysis",
    
    h2("경제 수준과 자연재해 사망률"),
    
    wellPanel(
      h4("핵심 분석 질문"),
      
      p("1인당 GDP 수준이 높은 국가일수록
         자연재해 사망률이 낮게 나타날까?")
    ),
    
    sidebarLayout(
      
      sidebarPanel(
        
        width = 3,
        
        h4("분석 조건"),
        
        selectInput(
          inputId = "analysis_region",
          label = "세계 지역 선택",
          choices = c(
            "전체 지역" = "All",
            sort(unique(na.omit(analysis_data$region)))
          ),
          selected = "All"
        ),
        
        selectInput(
          inputId = "analysis_country",
          label = "국가 선택",
          choices = c(
            "전체 국가" = "All",
            sort(unique(analysis_data$country))
          ),
          selected = "All"
        ),
        
        sliderInput(
          inputId = "analysis_year",
          label = "연도 범위 선택",
          min = min(analysis_data$year),
          max = max(analysis_data$year),
          value = range(analysis_data$year),
          step = 1,
          sep = ""
        ),
        
        sliderInput(
          inputId = "analysis_limit",
          label = "산점도 사망률 표시 상한",
          min = 0.1,
          max = 10,
          value = 1,
          step = 0.1
        ),
        
        checkboxInput(
          inputId = "show_trend",
          label = "GDP 구간별 추세선 표시",
          value = TRUE
        ),
        
        hr(),
        
        helpText(
          "GDP 집단은 현재 선택된 데이터를 기준으로
           하위, 중위, 상위 집단으로 재분류됩니다."
        ),
        
        helpText(
          "사망률 표시 상한은 산점도의 화면 범위만
           변경하며 실제 분석 결과에는 영향을
           주지 않습니다."
        )
      ),
      
      mainPanel(
        
        width = 9,
        
        h3("현재 분석 대상"),
        
        tableOutput("analysis_stats"),
        
        hr(),
        
        h3("Graph 4. GDP와 자연재해 사망률"),
        
        plotOutput(
          "gdp_scatter",
          height = "450px"
        ),
        
        hr(),
        
        h3("Graph 5. GDP 집단별 평균 사망률"),
        
        plotOutput(
          "gdp_mean_plot",
          height = "400px"
        ),
        
        hr(),
        
        h3("Graph 6. GDP 집단별 중앙값 사망률"),
        
        plotOutput(
          "gdp_median_plot",
          height = "400px"
        ),
        
        hr(),
        
        h3("GDP 집단별 세부 분석 결과"),
        
        tableOutput("gdp_group_table")
      )
    )
  ),
  
  # TAB 4. 주요 분석 결과
  tabPanel(
    "Key Findings",
    
    h2("주요 분석 결과 및 한계점"),
    
    p("전체 데이터의 분석 결과와 사용자가 선택한
       조건에 따른 분석 결과를 확인할 수 있습니다."),
    
    hr(),
    
    h3("1. 핵심 분석 질문"),
    
    wellPanel(
      h4("1인당 GDP 수준이 높은 국가일수록
          자연재해 사망률이 낮게 나타날까?")
    ),
    
    hr(),
    
    h3("2. 전체 데이터의 주요 분석 결과"),
    
    fluidRow(
      
      column(
        4,
        wellPanel(
          h4("분석 관측값"),
          h2("3,679"),
          p("1990~2025년 국가-연도 자료")
        )
      ),
      
      column(
        4,
        wellPanel(
          h4("스피어만 상관계수"),
          h2("-0.1859"),
          p("약한 음의 상관관계")
        )
      ),
      
      column(
        4,
        wellPanel(
          h4("GDP 집단별 평균 사망률"),
          h2(
            sprintf(
              "약 %.1f%% 차이",
              (1 - 
                 gdp_summary$mean_death[
                   gdp_summary$gdp_group == "High GDP"
                 ] /
                 gdp_summary$mean_death[
                   gdp_summary$gdp_group == "Low GDP"
                 ]
              ) * 100
            )
          ),
          p("상위 GDP 집단은 하위 집단보다 낮음")
        )
      )
    ),
    
    tags$ul(
      
      tags$li(
        "자연재해 사망률은 오른쪽으로 크게
         치우친 분포를 보이며 일부 극단값의
         영향을 받습니다."
      ),
      
      tags$li(
        "지역별 평균 사망률과 중앙값의 순위가
         다르게 나타납니다."
      ),
      
      tags$li(
        "전체 GDP 분석 표본에서는 GDP 수준이
         높아질수록 평균과 중앙값 사망률이
         모두 감소하는 모습을 보입니다."
      ),
      
      tags$li(
        "GDP와 자연재해 사망률 사이에는
         약한 음의 순위 상관관계가 존재합니다."
      )
    ),
    
    hr(),
    
    h3("3. 현재 선택 조건에 따른 자동 분석"),
    
    p("My Analysis 탭에서 분석 조건을 변경하면
       아래 결과도 자동으로 갱신됩니다."),
    
    wellPanel(
      h4("현재 분석 조건"),
      textOutput("current_conditions")
    ),
    
    wellPanel(
      h4("상관관계 분석"),
      textOutput("correlation_interpretation")
    ),
    
    wellPanel(
      h4("GDP 집단별 평균 사망률 분석"),
      textOutput("mean_interpretation")
    ),
    
    wellPanel(
      h4("GDP 집단별 중앙값 사망률 분석"),
      textOutput("median_interpretation")
    ),
    
    wellPanel(
      h4("핵심 분석 질문에 대한 답변"),
      textOutput("dynamic_conclusion")
    ),
    
    hr(),
    
    h3("4. 전체 데이터 분석의 종합 결론"),
    
    p("전체 분석 표본에서 1인당 GDP 수준이 높은
       관측값일수록 자연재해 사망률이 낮게
       나타나는 경향을 확인하였습니다."),
    
    p("경제 수준이 높은 국가에서는 재난 예방
       인프라, 의료체계, 조기경보 시스템 및
       재난 대응 역량 등이 상대적으로 잘
       갖추어져 있을 가능성이 있습니다."),
    
    p("다만 상관관계의 강도가 크지 않으며,
       이러한 요인들을 직접 분석한 것은 아니므로
       GDP가 사망률 감소의 직접적인 원인이라고
       단정할 수는 없습니다."),
    
    hr(),
    
    h3("5. 분석의 한계"),
    
    tags$ol(
      
      tags$li(
        strong("상관관계와 인과관계의 차이: "),
        "본 분석은 두 변수 간의 관계를 탐색한
         것으로 인과관계를 검증하지 않았습니다."
      ),
      
      tags$li(
        strong("자연재해 특성의 차이: "),
        "자연재해의 발생 빈도, 강도, 유형 및
         지리적 특성을 통제하지 않았습니다."
      ),
      
      tags$li(
        strong("기타 설명변수의 부재: "),
        "의료체계, 인프라, 정부의 재난 대응 역량
         등의 영향을 직접 분석하지 않았습니다."
      ),
      
      tags$li(
        strong("결측값과 표본 선택: "),
        "GDP와 사망률 자료가 모두 존재하는
         관측값만 관계 분석에 활용하였습니다."
      ),
      
      tags$li(
        strong("국가별 반복 관측: "),
        "동일한 국가의 여러 연도 자료가 포함되어
         있어 관측값 간 독립성이 보장되지 않습니다."
      ),
      
      tags$li(
        strong("GDP 집단 분류 기준: "),
        "국가 수가 아닌 국가-연도 관측값 수를
         기준으로 3개 집단을 구성하였습니다.
         동일한 GDP 값도 집단 경계에서 서로
         다른 집단에 배정될 수 있습니다."
      ),
      
      tags$li(
        strong("EDA 자료의 구성: "),
        "전체 사망률 분포에는 국가 및 집계 지역
         자료가 포함되어 있습니다.
         연도별 추세와 GDP 관계 분석에서는
         영문 3자리 국가 코드 자료를 사용합니다."
      ),
      
      tags$li(
        strong("인구 가중치 미적용: "),
        "평균 사망률은 관측값의 단순 평균으로,
         세계 전체 인구의 사망률과는 다릅니다."
      )
    ),
    
    hr(),
    
    h3("6. 향후 연구 방향"),
    
    p("자연재해의 강도와 발생 빈도, 의료 인프라,
       재난 대응 역량 등의 추가 변수를 활용한
       다변량 분석을 통해 경제 수준과 자연재해
       사망률의 관계를 더욱 구체적으로
       분석할 수 있을 것입니다.")
  )
)


# ==========================================
# 15. Shiny App - Server
# ==========================================

server <- function(input, output, session) {
  # ==========================================
  # EDA 사용자 선택 및 반응형 데이터 처리
  # ==========================================
  
  # 1. 선택한 지역에 따라 국가 목록 변경
  observeEvent(input$eda_region, {
    
    available_data <- eda_data
    
    if (input$eda_region != "All") {
      
      available_data <- available_data %>%
        filter(region == input$eda_region)
      
    }
    
    updateSelectInput(
      session,
      inputId = "eda_country",
      choices = c(
        "전체" = "All",
        sort(unique(available_data$country))
      ),
      selected = "All"
    )
  })
  
  
  # 2. 사용자 선택에 따른 데이터 필터링
  filtered_eda <- reactive({
    
    req(
      input$eda_region,
      input$eda_country,
      input$eda_year
    )
    
    df <- eda_data
    
    # 지역 조건
    if (input$eda_region != "All") {
      
      df <- df %>%
        filter(region == input$eda_region)
      
    }
    
    # 국가 조건
    if (input$eda_country != "All") {
      
      df <- df %>%
        filter(country == input$eda_country)
      
    }
    
    # 연도 조건
    df <- df %>%
      filter(
        year >= input$eda_year[1],
        year <= input$eda_year[2]
      )
    
    return(df)
  })
  
  
  # 3. 현재 선택된 관측값 수 표시
  output$eda_count <- renderText({
    
    df <- filtered_eda()
    
    paste0(
      "현재 선택된 관측값: ",
      format(nrow(df), big.mark = ","),
      "개"
    )
  })
  
  
  # 4. 선택된 데이터의 기초통계량 계산
  output$eda_stats <- renderTable({
    
    df <- filtered_eda()
    
    validate(
      need(nrow(df) > 0,
           "선택한 조건에 해당하는 데이터가 없습니다.")
    )
    
    data.frame(
      "통계량" = c(
        "관측값 수",
        "평균",
        "중앙값",
        "최솟값",
        "최댓값",
        "표준편차"
      ),
      
      "결과" = c(
        nrow(df),
        mean(df$death_rate),
        median(df$death_rate),
        min(df$death_rate),
        max(df$death_rate),
        sd(df$death_rate)
      ),
      
      check.names = FALSE
    )
    
  }, digits = 3, striped = TRUE, bordered = TRUE)
  
  # ==========================================
  # Graph 1. 자연재해 사망률 분포
  # ==========================================
  
  output$distribution_plot <- renderPlot({
    
    df <- filtered_eda()
    
    validate(
      need(
        nrow(df) > 0,
        "선택한 조건에 해당하는 데이터가 없습니다."
      )
    )
    
    # 전체 선택 표본의 평균과 중앙값
    mean_value <- mean(df$death_rate)
    median_value <- median(df$death_rate)
    
    # 현재 표시 범위에 포함되는 관측값 수
    visible_n <- sum(
      df$death_rate <= input$eda_limit
    )
    
    # 화면에 표시할 관측값만 별도로 추출
    df_visible <- df %>%
      filter(
        death_rate >= 0,
        death_rate <= input$eda_limit
      )
    
    ggplot(df_visible, aes(x = death_rate)) +
      
      geom_histogram(
        breaks = seq(
          0,
          input$eda_limit,
          length.out = 41
        ),
        fill = "#24476A",
        color = "white",
        linewidth = 0.2,
        alpha = 0.9
      ) +
      
      geom_vline(
        xintercept = mean_value,
        color = "#298778",
        linetype = "dashed",
        linewidth = 1
      ) +
      
      geom_vline(
        xintercept = median_value,
        color = "#E69F00",
        linetype = "dashed",
        linewidth = 1
      ) +
      
      coord_cartesian(
        xlim = c(0, input$eda_limit)
      ) +
      
      labs(
        title = "자연재해 사망률 분포",
        
        subtitle = paste0(
          "평균: ", round(mean_value, 3),
          " | 중앙값: ", round(median_value, 3)
        ),
        
        x = "자연재해 사망률 (인구 10만 명당)",
        
        y = "관측값 수",
        
        caption = paste0(
          "청록색 점선: 평균 | 주황색 점선: 중앙값",
          "\n표시 범위 내 관측값: ",
          format(visible_n, big.mark = ","),
          " / ",
          format(nrow(df), big.mark = ","),
          "개"
        )
      ) +
      
      app_theme()
    
  })
  
  # ==========================================
  # Graph 2. 지역별 자연재해 사망률 비교
  # ==========================================
  
  output$region_plot <- renderPlot({
    
    df <- filtered_eda() %>%
      filter(!is.na(region))
    
    validate(
      need(
        nrow(df) > 0,
        "선택한 조건에 해당하는 지역 자료가 없습니다."
      )
    )
    
    # 사용자가 선택한 통계량 계산
    region_result <- df %>%
      group_by(region) %>%
      summarise(
        n = n(),
        
        value = if (input$eda_stat == "mean") {
          mean(death_rate)
        } else {
          median(death_rate)
        },
        
        .groups = "drop"
      )
    
    # 그래프 제목에 사용할 통계량 이름
    stat_name <- if (input$eda_stat == "mean") {
      "평균"
    } else {
      "중앙값"
    }
    
    # 통계량에 따른 색상 선택
    bar_color <- if (input$eda_stat == "mean") {
      "#24476A"
    } else {
      "#298778"
    }
    
    ggplot(
      region_result,
      aes(
        x = reorder(region, value),
        y = value
      )
    ) +
      
      geom_col(
        fill = bar_color,
        width = 0.65
      ) +
      
      geom_text(
        aes(label = round(value, 3)),
        hjust = -0.15,
        size = 4
      ) +
      
      coord_flip() +
      
      scale_y_continuous(
        expand = expansion(
          mult = c(0, 0.25)
        )
      ) +
      
      labs(
        title = paste0(
          "지역별 자연재해 사망률 ",
          stat_name,
          " 비교"
        ),
        
        subtitle = paste0(
          "분석 관측값: ",
          format(nrow(df), big.mark = ","),
          "개"
        ),
        
        x = NULL,
        
        y = paste0(
          stat_name,
          " 사망률 (인구 10만 명당)"
        ),
        
        caption = "지역 정보가 없는 관측값은 제외"
      ) +
      
      app_theme()
    
  })
  
  # ==========================================
  # Graph 3. 연도별 자연재해 사망률 추세
  # ==========================================
  
  output$trend_plot <- renderPlot({
    
    df <- filtered_eda() %>%
      filter(grepl("^[A-Z]{3}$", code))
    
    validate(
      need(
        nrow(df) > 0,
        "선택한 조건에 해당하는 국가 자료가 없습니다."
      )
    )
    
    # 연도별 통계량 계산
    trend_result <- df %>%
      group_by(year) %>%
      summarise(
        n = n(),
        
        value = if (input$eda_stat == "mean") {
          mean(death_rate)
        } else {
          median(death_rate)
        },
        
        .groups = "drop"
      ) %>%
      complete(
        year = seq(
          min(year),
          max(year),
          by = 1
        )
      ) %>%
      arrange(year)
    
    stat_name <- if (input$eda_stat == "mean") {
      "평균"
    } else {
      "중앙값"
    }
    
    ggplot(
      trend_result,
      aes(x = year, y = value)
    ) +
      
      geom_line(
        color = "#24476A",
        linewidth = 0.9,
        na.rm = TRUE
      ) +
      
      geom_point(
        color = "#298778",
        size = 1.8,
        alpha = 0.8,
        na.rm = TRUE
      ) +
      
      scale_x_continuous(
        breaks = scales::breaks_pretty(n = 8)
      ) +
      
      labs(
        title = paste0(
          "연도별 자연재해 사망률 ",
          stat_name,
          " 추세"
        ),
        
        subtitle = paste0(
          input$eda_year[1],
          "~",
          input$eda_year[2],
          "년"
        ),
        
        x = "연도",
        
        y = paste0(
          stat_name,
          " 사망률 (인구 10만 명당)"
        ),
        
        caption = paste0(
          "국가별 사망률의 단순 ",
          stat_name,
          "이며 인구 가중치를 적용하지 않음.",
          "\n연도마다 관측 대상 국가와 관측값 수가 다를 수 있음."
        )
      ) +
      
      app_theme()
    
  })
  
  # ==========================================
  # My Analysis 반응형 데이터 처리
  # ==========================================
  
  # 1. 지역 선택에 따른 국가 목록 변경
  observeEvent(input$analysis_region, {
    
    available_data <- analysis_data
    
    if (input$analysis_region != "All") {
      
      available_data <- available_data %>%
        filter(region == input$analysis_region)
    }
    
    updateSelectInput(
      session,
      inputId = "analysis_country",
      choices = c(
        "전체 국가" = "All",
        sort(unique(available_data$country))
      ),
      selected = "All"
    )
  })
  
  
  # 2. 사용자 선택에 따른 데이터 필터링
  filtered_analysis <- reactive({
    
    req(
      input$analysis_region,
      input$analysis_country,
      input$analysis_year
    )
    
    df <- analysis_data
    
    if (input$analysis_region != "All") {
      
      df <- df %>%
        filter(region == input$analysis_region)
    }
    
    if (input$analysis_country != "All") {
      
      df <- df %>%
        filter(country == input$analysis_country)
    }
    
    df <- df %>%
      filter(
        year >= input$analysis_year[1],
        year <= input$analysis_year[2]
      )
    
    return(df)
  })
  
  
  # 3. GDP 집단 재분류 및 통계량 계산
  reactive_gdp_summary <- reactive({
    
    df <- filtered_analysis()
    
    validate(
      need(
        nrow(df) >= 3,
        "GDP 집단을 비교하려면 최소 3개의 관측값이 필요합니다."
      ),
      
      need(
        n_distinct(df$gdp) >= 3,
        "GDP 값의 다양성이 부족하여 집단 비교가 어렵습니다."
      )
    )
    
    df %>%
      mutate(
        gdp_group = ntile(gdp, 3),
        
        gdp_group = factor(
          gdp_group,
          levels = c(1, 2, 3),
          labels = c(
            "Low GDP",
            "Middle GDP",
            "High GDP"
          )
        )
      ) %>%
      
      group_by(gdp_group) %>%
      
      summarise(
        n = n(),
        min_gdp = min(gdp),
        max_gdp = max(gdp),
        mean_death = mean(death_rate),
        median_death = median(death_rate),
        .groups = "drop"
      )
  })
  
  
  # 4. 스피어만 상관계수 계산
  reactive_corr <- reactive({
    
    df <- filtered_analysis()
    
    if (
      nrow(df) < 3 ||
      n_distinct(df$gdp) < 2 ||
      n_distinct(df$death_rate) < 2
    ) {
      
      return(NA_real_)
    }
    
    cor(
      df$gdp,
      df$death_rate,
      method = "spearman"
    )
  })
  
  
  # 5. 현재 분석 대상 표시
  output$analysis_stats <- renderTable({
    
    df <- filtered_analysis()
    
    corr_value <- reactive_corr()
    
    data.frame(
      
      "분석 항목" = c(
        "관측값 수",
        "분석 대상 국가 수",
        "스피어만 상관계수"
      ),
      
      "결과" = c(
        format(nrow(df), big.mark = ","),
        
        format(
          n_distinct(df$country),
          big.mark = ","
        ),
        
        if (is.na(corr_value)) {
          "계산 불가"
        } else {
          sprintf("%.4f", corr_value)
        }
      ),
      
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  
  # 6. GDP 집단별 세부 결과 표
  output$gdp_group_table <- renderTable({
    
    reactive_gdp_summary() %>%
      transmute(
        "GDP 집단" = gdp_group,
        "관측값 수" = n,
        "최소 GDP" = round(min_gdp, 0),
        "최대 GDP" = round(max_gdp, 0),
        "평균 사망률" = round(mean_death, 3),
        "중앙값 사망률" = round(median_death, 3)
      )
    
  }, digits = 3, striped = TRUE, bordered = TRUE)
  
  # ==========================================
  # Graph 4. GDP와 자연재해 사망률 산점도
  # ==========================================
  
  output$gdp_scatter <- renderPlot({
    
    df <- filtered_analysis()
    
    validate(
      need(
        nrow(df) > 0,
        "선택한 조건에 해당하는 데이터가 없습니다."
      )
    )
    
    corr_value <- reactive_corr()
    
    corr_text <- if (is.na(corr_value)) {
      
      "계산 불가"
      
    } else {
      
      sprintf("%.4f", corr_value)
    }
    
    # 기본 산점도
    p <- ggplot(
      df,
      aes(
        x = gdp / 10000,
        y = death_rate
      )
    ) +
      
      geom_point(
        color = "#24476A",
        alpha = 0.3,
        size = 1.8
      )
    
    # GDP 10분위 집단별 중앙값 추세선
    if (
      isTRUE(input$show_trend) &&
      nrow(df) >= 10 &&
      n_distinct(df$gdp) >= 10
    ) {
      
      trend_data <- df %>%
        
        mutate(
          gdp_decile = ntile(gdp, 10)
        ) %>%
        
        group_by(gdp_decile) %>%
        
        summarise(
          median_gdp = median(gdp),
          median_death = median(death_rate),
          .groups = "drop"
        )
      
      p <- p +
        
        geom_line(
          data = trend_data,
          
          aes(
            x = median_gdp / 10000,
            y = median_death
          ),
          
          inherit.aes = FALSE,
          color = "#E69F00",
          linewidth = 1.4
        ) +
        
        geom_point(
          data = trend_data,
          
          aes(
            x = median_gdp / 10000,
            y = median_death
          ),
          
          inherit.aes = FALSE,
          color = "#E69F00",
          size = 2.5
        )
    }
    
    p +
      
      scale_y_continuous(
        trans = "sqrt"
      ) +
      
      coord_cartesian(
        ylim = c(0, input$analysis_limit)
      ) +
      
      labs(
        title = "1인당 GDP와 자연재해 사망률",
        
        subtitle = paste0(
          "Spearman 상관계수: ",
          corr_text,
          " | 관측값: ",
          format(nrow(df), big.mark = ","),
          "개"
        ),
        
        x = "1인당 GDP (1만 달러 단위)",
        
        y = "자연재해 사망률 (인구 10만 명당)",
        
        caption = paste0(
          
          "Y축: 제곱근 변환 적용",
          
          if (!isTRUE(input$show_trend)) {
            
            "\nGDP 구간별 추세선 표시 해제"
            
          } else if (
            nrow(df) < 10 ||
            n_distinct(df$gdp) < 10
          ) {
            
            "\n관측값 또는 GDP 고유값 부족으로 추세선 생략"
            
          } else {
            
            "\n주황색 선: GDP 10분위 집단별 중앙값 연결"
          },
          
          "\n표시 범위 변경은 상관계수에 영향을 주지 않음."
        )
      ) +
      
      app_theme()
    
  })
  
  # ==========================================
  # Graph 5. GDP 집단별 평균 사망률
  # ==========================================
  
  output$gdp_mean_plot <- renderPlot({
    
    df <- reactive_gdp_summary()
    
    ggplot(
      df,
      
      aes(
        x = gdp_group,
        y = mean_death,
        fill = gdp_group
      )
    ) +
      
      geom_col(
        width = 0.6
      ) +
      
      geom_text(
        aes(
          label = sprintf("%.3f", mean_death)
        ),
        
        vjust = -0.5,
        size = 5
      ) +
      
      scale_fill_manual(
        values = c(
          "Low GDP" = "#C75B39",
          "Middle GDP" = "#E6B450",
          "High GDP" = "#298778"
        )
      ) +
      
      scale_y_continuous(
        expand = expansion(
          mult = c(0, 0.2)
        )
      ) +
      
      labs(
        title = "GDP 집단별 평균 자연재해 사망률",
        
        subtitle = paste0(
          "전체 분석 관측값: ",
          format(sum(df$n), big.mark = ","),
          "개"
        ),
        
        x = "GDP 수준",
        
        y = "평균 사망률 (인구 10만 명당)",
        
        caption = paste0(
          "현재 선택된 관측값을 GDP 수준에 따라 ",
          "3개 집단으로 분류"
        )
      ) +
      
      app_theme() +
      
      theme(
        legend.position = "none"
      )
    
  })
  
  # ==========================================
  # Graph 6. GDP 집단별 중앙값 사망률
  # ==========================================
  
  output$gdp_median_plot <- renderPlot({
    
    df <- reactive_gdp_summary()
    
    ggplot(
      df,
      
      aes(
        x = gdp_group,
        y = median_death,
        fill = gdp_group
      )
    ) +
      
      geom_col(
        width = 0.6
      ) +
      
      geom_text(
        aes(
          label = sprintf("%.3f", median_death)
        ),
        
        vjust = -0.5,
        size = 5
      ) +
      
      scale_fill_manual(
        values = c(
          "Low GDP" = "#C75B39",
          "Middle GDP" = "#E6B450",
          "High GDP" = "#298778"
        )
      ) +
      
      scale_y_continuous(
        expand = expansion(
          mult = c(0, 0.2)
        )
      ) +
      
      labs(
        title = "GDP 집단별 중앙값 자연재해 사망률",
        
        subtitle = "극단값의 영향을 줄인 GDP 집단별 비교",
        
        x = "GDP 수준",
        
        y = "중앙값 사망률 (인구 10만 명당)",
        
        caption = paste0(
          "현재 선택된 관측값을 GDP 수준에 따라 ",
          "3개 집단으로 분류"
        )
      ) +
      
      app_theme() +
      
      theme(
        legend.position = "none"
      )
    
  })
  
  # ==========================================
  # Key Findings - 실시간 분석 및 자동 해석
  # ==========================================
  
  # 1. 현재 분석 조건 표시
  output$current_conditions <- renderText({
    
    df <- filtered_analysis()
    
    region_name <- if (input$analysis_region == "All") {
      "전체 지역"
    } else {
      input$analysis_region
    }
    
    country_name <- if (input$analysis_country == "All") {
      "전체 국가"
    } else {
      input$analysis_country
    }
    
    paste0(
      "지역: ", region_name,
      " | 국가: ", country_name,
      " | 기간: ", input$analysis_year[1],
      "~", input$analysis_year[2], "년",
      " | 관측값: ",
      format(nrow(df), big.mark = ","),
      "개"
    )
  })
  
  
  # 2. 스피어만 상관계수 자동 해석
  output$correlation_interpretation <- renderText({
    
    r <- reactive_corr()
    
    if (is.na(r)) {
      return(
        "관측값이 부족하거나 변수의 값이 일정하여
         상관계수를 계산할 수 없습니다."
      )
    }
    
    strength <- if (abs(r) < 0.1) {
      "매우 약한"
    } else if (abs(r) < 0.3) {
      "약한"
    } else if (abs(r) < 0.5) {
      "중간 수준의"
    } else if (abs(r) < 0.7) {
      "비교적 강한"
    } else {
      "강한"
    }
    
    if (r == 0) {
      
      return(
        "스피어만 상관계수가 0으로,
         순위 상관관계가 나타나지 않습니다."
      )
    }
    
    direction <- if (r < 0) {
      "음의"
    } else {
      "양의"
    }
    
    explanation <- if (r < 0) {
      "GDP가 높을수록 자연재해 사망률이
       낮게 나타나는 경향이 있습니다."
    } else {
      "GDP가 높을수록 자연재해 사망률이
       높게 나타나는 경향이 있습니다."
    }
    
    paste0(
      "현재 스피어만 상관계수는 ",
      sprintf("%.4f", r),
      "로, ", strength, " ", direction,
      " 상관관계가 나타납니다. ",
      explanation,
      " 다만 이는 기술적인 상관관계 해석이며,
        통계적 유의성이나 인과관계를
        의미하지 않습니다."
    )
  })
  
  
  # 3. 평균 및 중앙값 비교에 사용할 공통 함수
  interpret_gdp_difference <- function(
    low, high, stat_name
  ) {
    
    result <- paste0(
      "하위 GDP 집단의 ", stat_name,
      " 사망률은 ", sprintf("%.3f", low),
      "이고, 상위 GDP 집단은 ",
      sprintf("%.3f", high), "입니다. "
    )
    
    if (high < low) {
      
      difference <- (low - high) / low * 100
      
      result <- paste0(
        result,
        "상위 GDP 집단의 ", stat_name,
        " 사망률은 하위 집단보다 약 ",
        sprintf("%.1f", difference),
        "% 낮게 나타납니다."
      )
      
    } else if (high > low) {
      
      if (low > 0) {
        
        difference <- (high - low) / low * 100
        
        result <- paste0(
          result,
          "상위 GDP 집단의 ", stat_name,
          " 사망률은 하위 집단보다 약 ",
          sprintf("%.1f", difference),
          "% 높게 나타납니다."
        )
        
      } else {
        
        result <- paste0(
          result,
          "하위 집단의 사망률이 0이므로
           상대적인 증가율은 계산할 수 없습니다."
        )
      }
      
    } else {
      
      result <- paste0(
        result,
        "두 집단의 ", stat_name,
        " 사망률은 동일합니다."
      )
    }
    
    return(result)
  }
  
  
  # 4. GDP 집단별 평균 사망률 자동 해석
  output$mean_interpretation <- renderText({
    
    df <- reactive_gdp_summary()
    
    low <- df$mean_death[
      df$gdp_group == "Low GDP"
    ]
    
    high <- df$mean_death[
      df$gdp_group == "High GDP"
    ]
    
    interpret_gdp_difference(
      low,
      high,
      "평균"
    )
  })
  
  
  # 5. GDP 집단별 중앙값 사망률 자동 해석
  output$median_interpretation <- renderText({
    
    df <- reactive_gdp_summary()
    
    low <- df$median_death[
      df$gdp_group == "Low GDP"
    ]
    
    high <- df$median_death[
      df$gdp_group == "High GDP"
    ]
    
    interpret_gdp_difference(
      low,
      high,
      "중앙값"
    )
  })
  
  
  # 6. 핵심 분석 질문에 대한 자동 결론
  output$dynamic_conclusion <- renderText({
    
    df <- filtered_analysis()
    
    r <- reactive_corr()
    
    if (
      nrow(df) < 3 ||
      n_distinct(df$gdp) < 3 ||
      is.na(r)
    ) {
      
      return(
        "현재 선택된 자료만으로는 충분한
         분석 결과를 도출하기 어렵습니다.
         지역 또는 연도 범위를 확대해 주세요."
      )
    }
    
    summary_df <- reactive_gdp_summary()
    
    low_mean <- summary_df$mean_death[
      summary_df$gdp_group == "Low GDP"
    ]
    
    high_mean <- summary_df$mean_death[
      summary_df$gdp_group == "High GDP"
    ]
    
    low_median <- summary_df$median_death[
      summary_df$gdp_group == "Low GDP"
    ]
    
    high_median <- summary_df$median_death[
      summary_df$gdp_group == "High GDP"
    ]
    
    if (
      r <= -0.1 &&
      high_mean < low_mean &&
      high_median < low_median
    ) {
      
      result <- paste0(
        "현재 선택된 자료에서는 GDP 수준이
         높을수록 자연재해 사망률이 낮아지는
         경향이 나타납니다. 음의 상관관계와
         GDP 집단별 평균 및 중앙값 비교 결과가
         모두 이러한 경향을 뒷받침합니다."
      )
      
    } else if (
      r >= 0.1 &&
      high_mean > low_mean &&
      high_median > low_median
    ) {
      
      result <- paste0(
        "현재 선택된 자료에서는 GDP 수준이
         높을수록 자연재해 사망률이 높아지는
         경향이 나타납니다. 이는 전체 데이터의
         분석 결과와 다른 모습입니다."
      )
      
    } else if (abs(r) < 0.1) {
      
      result <- paste0(
        "현재 선택된 자료에서는 GDP와
         자연재해 사망률 사이의 순위 상관관계가
         매우 약하게 나타납니다.
         뚜렷한 관계가 있다고 해석하기 어렵습니다."
      )
      
    } else {
      
      result <- paste0(
        "현재 선택된 자료에서는 상관계수와
         GDP 집단별 평균 및 중앙값 비교 결과가
         일관된 방향을 보이지 않습니다.
         따라서 GDP 수준과 자연재해 사망률의
         관계를 단순하게 일반화하기 어렵습니다."
      )
    }
    
    if (n_distinct(df$country) == 1) {
      
      result <- paste0(
        result,
        " 현재 분석은 단일 국가의 연도별
         자료를 비교한 결과입니다."
      )
    }
    
    paste0(
      result,
      " 이러한 결과는 탐색적 분석에 기반하며
        인과관계를 의미하지 않습니다."
    )
  })
  
  
  # 데이터 주요 변수 소개 표
  output$variable_table <- renderTable({
    
    data.frame(
      "변수명" = c(
        "Entity",
        "Code",
        "Year",
        "Deaths per 100,000",
        "GDP per capita",
        "World region according to OWID"
      ),
      
      "변수 설명" = c(
        "국가 또는 지역 이름",
        "국가 또는 지역 식별 코드",
        "관측 연도",
        "인구 10만 명당 자연재해 사망자 수",
        "물가와 생활비 차이를 조정한 1인당 GDP",
        "OWID 기준 세계 지역 분류"
      ),
      
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE)
  
}

# ==========================================
# 16. Shiny App 실행
# ==========================================

shinyApp(ui = ui, server = server)



