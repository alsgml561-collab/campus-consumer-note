# -------------------------------------------------------------------------
# 0. 패키지 (배포용: 서버가 library() 호출을 읽어 필요한 패키지를 자동 설치합니다)
# -------------------------------------------------------------------------
library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(scales)
library(lubridate)
library(showtext)
library(sysfonts)

# 서버(Linux)에는 한글 폰트가 없는 경우가 많아 그래프 글자가 깨질 수 있으므로
# Noto Sans KR을 불러와 그래프에 적용합니다. (인터넷 연결 실패 시 기본 폰트 사용)
plot_font <- tryCatch({
  font_add_google("Noto Sans KR", "notokr")
  "notokr"
}, error = function(e) "")
if (nzchar(plot_font)) {
  showtext_auto()
  theme_set(theme_gray(base_family = plot_font))
  update_geom_defaults("text", list(family = plot_font))
}

# -------------------------------------------------------------------------
# 1. 주거 유형별(통학생 / 자취생 / 기숙사생) 또래 평균 기준표 정의
# -------------------------------------------------------------------------
get_peer_benchmark <- function(type, rent_amt = 310000) {
  if (type == "통학생") {
    return(list(
      type = "통학생",
      desc = "주 4~5일 등교 · 대중교통비 비중 높음 · 주거/공과금 없음",
      peer_avg_monthly = 510000,
      peer_ratios = c(
        "식비" = 39.5,
        "교통비" = 14.0,
        "여가비" = 17.4,
        "생활용품비" = 8.5,
        "의류·미용비" = 11.3,
        "기타·공과금" = 9.3
      )
    ))
  } else if (type == "자취생") {
    base_living <- 680000
    rent_val <- as.numeric(rent_amt)
    return(list(
      type = "자취생",
      desc = paste0("원룸 자취 · 생활비 평균 680,000원 + 월세 ", comma(rent_val), "원 반영"),
      peer_avg_monthly = base_living + rent_val,
      peer_ratios = c(
        "식비" = 34.0,
        "교통비" = 5.5,
        "여가비" = 11.5,
        "생활용품비" = 12.5,
        "의류·미용비" = 8.5,
        "기타·공과금" = 28.0
      )
    ))
  } else {
    return(list(
      type = "기숙사생",
      desc = "교내 기숙사 · 학식/카페/여가 중심 · 교통비·공과금 비중 낮음",
      peer_avg_monthly = 440000,
      peer_ratios = c(
        "식비" = 43.0,
        "교통비" = 6.0,
        "여가비" = 21.0,
        "생활용품비" = 11.0,
        "의류·미용비" = 12.0,
        "기타·공과금" = 7.0
      )
    ))
  }
}

# 2026년 11월 기준 초기 지출 내역 (67건, 순소비 465,000원)
create_initial_personal_df <- function() {
  nov_dates <- seq(as.Date("2026-11-01"), as.Date("2026-11-30"), by = "day")
  cats <- c(
    rep("식사", 28), rep("생활용품", 8), rep("교통", 10),
    rep("카페·간식", 10), rep("문화·여가", 5), rep("쇼핑·미용", 3),
    rep("기타", 2), rep("미분류", 1)
  )
  amts <- c(
    rep(8000, 20), rep(8200, 7), 8125,
    rep(7150, 7), 7145,
    rep(5115, 10),
    rep(4930, 9), 4920,
    rep(7160, 4), 7165,
    9000, 9000, 8970,
    7440, 7440,
    4185
  )
  school_dates <- nov_dates[wday(nov_dates, week_start = 1) %in% 1:4]
  weekend_dates <- nov_dates[wday(nov_dates, week_start = 1) %in% 5:7]
  tx_dates <- c(rep(school_dates, length.out = 52), rep(weekend_dates, length.out = 15))
  
  data.frame(
    날짜 = sort(tx_dates, decreasing = TRUE),
    가맹점 = paste0(cats, " 내역 #", 1:67),
    카테고리 = cats,
    유형 = rep("결제", 67),
    금액 = amts,
    stringsAsFactors = FALSE
  )
}

create_empty_tx_df <- function() {
  data.frame(
    날짜 = as.Date(character()),
    가맹점 = character(),
    카테고리 = character(),
    유형 = character(),
    금액 = numeric(),
    stringsAsFactors = FALSE
  )
}

calc_grade_from_ratio <- function(ratio) {
  if (is.na(ratio) || is.infinite(ratio)) return("-")
  if (ratio <= 0.75) return("S")
  if (ratio <= 0.95) return("A")
  if (ratio <= 1.10) return("B")
  if (ratio <= 1.25) return("C")
  return("D")
}

# -------------------------------------------------------------------------
# 2. UI 구성
# -------------------------------------------------------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      @import url('https://cdn.jsdelivr.net/gh/orioncactus/pretendard/dist/web/static/pretendard.css');

      body {
        font-family: 'Pretendard', -apple-system, BlinkMacSystemFont, sans-serif;
        background-color: #EEF2F6;
        color: #1E293B;
        margin: 0;
        padding: 0;
        zoom: 0.82;   /* [수정] 전체 화면 축소 (0.75~0.9 사이에서 조절 가능) */
      }
      .top-navbar {
        background-color: #162E4D;
        color: #FFFFFF;
        height: 58px;
        padding: 0 28px;
        display: flex;
        align-items: center;
        justify-content: space-between;
        position: fixed;
        top: 0; left: 0; right: 0;
        z-index: 1000;
        box-shadow: 0 2px 6px rgba(0,0,0,0.12);
      }
      .nav-left-group { display: flex; align-items: center; gap: 20px; }
      .brand-title {
        display: flex; align-items: center; gap: 10px;
        font-size: 18px; font-weight: 800; letter-spacing: -0.3px;
      }
      .period-pill { font-size: 13px; color: #CBD5E1; font-weight: 500; }
      .sample-tag {
        background-color: rgba(255,255,255,0.14);
        color: #E2E8F0;
        font-size: 11.5px; font-weight: 600;
        padding: 3px 10px; border-radius: 99px;
      }
      .nav-right-links { display: flex; align-items: center; gap: 16px; }
      .top-tab-btn {
        background: none; border: none; color: #CBD5E1;
        font-size: 13.5px; font-weight: 600; cursor: pointer;
        padding: 6px 4px; border-bottom: 2px solid transparent;
      }
      .top-tab-btn.active, .top-tab-btn:hover {
        color: #FFFFFF; border-bottom: 2px solid #60A5FA;
      }
      .btn-upload-cta {
        background-color: #288D5B;
        color: #FFFFFF !important;
        border: none;
        border-radius: 8px;
        padding: 6px 13px;
        font-size: 13px;
        font-weight: 700;
        cursor: pointer;
        transition: background 0.15s;
      }
      .btn-upload-cta:hover { background-color: #21754B; }

      .layout-body { display: flex; padding-top: 58px; min-height: 100vh; }
      .left-sidebar {
        width: 215px;
        background-color: #FFFFFF;
        border-right: 1px solid #E2E8F0;
        padding: 18px 14px;
        display: flex;
        flex-direction: column;
        justify-content: space-between;
        position: fixed;
        top: 58px; bottom: 0; left: 0;
        overflow-y: auto;
      }
      .side-btn {
        display: flex; align-items: center; gap: 10px;
        width: 100%; padding: 10px 14px; margin-bottom: 5px;
        border: none; border-radius: 10px; background: transparent;
        color: #475569; font-size: 13.5px; font-weight: 600;
        text-align: left; cursor: pointer;
      }
      .side-btn:hover { background-color: #F1F5F9; color: #162E4D; }
      .side-btn.active { background-color: #162E4D; color: #FFFFFF; }
      .eco-box {
        background-color: #EBF4F8;
        border-radius: 14px;
        padding: 14px 12px;
        text-align: center;
        font-size: 12px;
        color: #334155;
        line-height: 1.45;
      }

      .content-area {
        margin-left: 215px;
        flex: 1;
        padding: 16px 24px;
        max-width: 1400px;
      }
      .welcome-row {
        display: flex;
        justify-content: space-between;
        align-items: center;
        margin-bottom: 12px;
        gap: 12px;
        flex-wrap: wrap;
      }
      .welcome-title { font-size: 24px; font-weight: 800; color: #0F172A; margin: 0; }
      .welcome-sub { font-size: 13.5px; color: #64748B; margin-top: 4px; }

      .persona-bar { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; }
      .persona-label {
        background: #FFFFFF; border: 1px solid #CBD5E1;
        border-radius: 10px; padding: 7px 12px;
        font-size: 13px; font-weight: 600; color: #334155;
      }
      .persona-bar .form-group { margin-bottom: 0 !important; width: 130px; }
      .persona-bar .selectize-input {
        border-radius: 10px !important; font-weight: 700; color: #0F172A;
        padding: 7px 12px !important; min-height: 36px !important;
      }
      .rent-inline-box {
        display: inline-flex;
        align-items: center;
        gap: 6px;
        background: #FFFFFF;
        border: 1px solid #93C5FD;
        border-radius: 10px;
        padding: 4px 10px;
        font-size: 12.5px;
        font-weight: 700;
        color: #1E3A8A;
      }
      .rent-inline-box .form-group { margin-bottom: 0 !important; width: 110px; }
      .rent-inline-box input {
        height: 28px !important; padding: 2px 8px !important;
        font-size: 12.5px !important; font-weight: 700 !important;
      }

      /* 상단 4개 핵심 KPI 카드 */
      .kpi-grid {
        display: grid;
        grid-template-columns: repeat(4, 1fr);
        gap: 16px;
        margin-bottom: 20px;
      }
      .kpi-card {
        background: #FFFFFF;
        border: 1px solid #E2E8F0;
        border-radius: 14px;
        padding: 16px 20px;
        display: flex;
        align-items: center;
        gap: 14px;
        box-shadow: 0 1px 3px rgba(15,23,42,0.03);
        min-height: 84px;
      }
      .kpi-icon-circle {
        width: 44px; height: 44px; border-radius: 50%;
        background-color: #E3F3EC; color: #248255;
        display: flex; align-items: center; justify-content: center;
        font-size: 19px; flex-shrink: 0;
      }
      .kpi-label-row {
        display: flex; align-items: center; gap: 7px; flex-wrap: wrap;
      }
      .kpi-label { font-size: 12.5px; color: #64748B; font-weight: 600; }
      .kpi-sub-pill {
        font-size: 11px; font-weight: 700;
        color: #248255; background-color: #E3F3EC;
        padding: 1px 7px; border-radius: 99px;
      }
      .kpi-value { font-size: 21px; font-weight: 800; color: #0F172A; margin-top: 3px; }

      /* 하단 사각 카드 정렬 레이아웃 */
      .dash-two-col {
        display: grid;
        grid-template-columns: 1fr 1fr;
        gap: 14px;
        margin-bottom: 14px;
        align-items: stretch;
      }
      .dash-bottom-grid {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: 16px;
        align-items: stretch;
      }
      /* 요일·수입·소비등급을 같은 크기의 카드로 배치 */
      .right-stack, .right-top-pair {
        display: contents;
      }
      .dash-bottom-grid > .white-card,
      .dash-bottom-grid .right-top-pair > .white-card,
      .dash-bottom-grid .right-stack > .white-card {
        min-width: 0;
        width: 100%;
      }
      .dash-bottom-grid .right-stack > .white-card:last-child {
        grid-column: 1 / -1;
      }

      .white-card {
        background: #FFFFFF;
        border: 1px solid #E2E8F0;
        border-radius: 16px;
        padding: 14px 16px;
        box-shadow: 0 1px 4px rgba(15,23,42,0.03);
        display: flex;
        flex-direction: column;
        justify-content: flex-start;
        height: auto;
        min-height: 0;
        box-sizing: border-box;
      }
      .card-hdr {
        font-size: 16.5px; font-weight: 800; color: #0F172A;
        display: flex; align-items: center; gap: 8px; margin: 0 0 4px 0;
      }
      .card-desc { font-size: 12.5px; color: #64748B; margin-bottom: 9px; }
      .card-foot {
        font-size: 11.5px; color: #94A3B8;
        border-top: 1px solid #F1F5F9;
        padding-top: 8px; margin-top: 10px;
        display: flex; justify-content: space-between; align-items: center;
      }

      .item-bar-row { display: flex; align-items: center; margin-bottom: 8px; font-size: 13px; }
      .item-name { width: 100px; color: #334155; font-weight: 600; }
      .item-track { flex: 1; height: 10px; background: #F1F5F9; border-radius: 4px; margin: 0 12px; overflow: hidden; }
      .item-fill { height: 100%; background-color: #288D5B; border-radius: 4px; }
      .item-pct { width: 52px; text-align: right; font-weight: 700; color: #1E293B; }

      .dow-row { display: flex; align-items: center; margin-bottom: 10px; font-size: 13px; }
      .dow-name { width: 28px; font-weight: 700; color: #334155; }
      .dow-track { flex: 1; height: 10px; margin: 0 12px; }
      .dow-fill { height: 100%; background-color: #288D5B; border-radius: 4px; }
      .dow-val { width: 72px; text-align: right; font-weight: 700; color: #1E293B; }
      .school-split-box {
        display: grid; grid-template-columns: 1fr 1fr;
        border-top: 1px solid #E2E8F0; border-bottom: 1px solid #E2E8F0;
        margin-top: 14px; padding: 12px 0;
      }
      .split-col { display: flex; align-items: center; justify-content: center; gap: 10px; }
      .split-col:first-child { border-right: 1px solid #E2E8F0; }

      .grade-circle {
        width: 72px; height: 72px; border-radius: 50%;
        display: flex; align-items: center; justify-content: center;
        font-size: 36px; font-weight: 900; flex-shrink: 0;
        box-shadow: inset 0 0 0 5px rgba(255,255,255,.72);
      }
      .grade-feature-card {
        border: 2px solid #B7DCC9;
        background: linear-gradient(135deg, #FFFFFF 0%, #F1FAF5 100%);
        padding: 18px 18px 14px;
        height: 100%;
        box-sizing: border-box;
      }
      .grade-feature-card .card-hdr { font-size: 18px; }
      .grade-feature-card .mini-grade-card {
        background: rgba(255,255,255,.88);
        border-color: #D7EADF;
        padding: 12px;
        min-height: 112px;
        min-width: 0;
      }
      .grade-caption { font-size: 12px; color: #64748B; font-weight: 700; margin-bottom: 4px; white-space: nowrap; }
      .grade-result { font-size: 17px; font-weight: 900; color: #0F172A; white-space: nowrap; }
      .grade-note { font-size: 12px; color: #475569; margin-top: 8px; line-height: 1.4; }
      .grade-S, .grade-A { background-color: #DCFCE7; color: #15803D; }
      .grade-B { background-color: #DDF3E4; color: #248255; }
      .grade-C { background-color: #FEF3C7; color: #B45309; }
      .grade-D { background-color: #FEE2E2; color: #B91C1C; }
      .grade-- { background-color: #F1F5F9; color: #64748B; }

      /* 소비등급은 위아래 두 줄로 배치해 카드의 빈 공간을 줄임 */
      .dual-grade-box {
        display: grid;
        grid-template-columns: minmax(0, 1fr);
        grid-template-rows: repeat(2, minmax(0, 1fr));
        gap: 10px;
        flex: 1;
        margin: 2px 0 8px;
      }
      .dual-grade-box .mini-grade-card {
        min-height: 0;
        height: 100%;
        padding: 12px 14px;
        gap: 14px;
      }
      .dual-grade-box .mini-grade-card > div:last-child { min-width: 0; }
      .dual-grade-box .mini-grade-card .grade-circle { width: 58px; height: 58px; font-size: 29px; }
      .mini-grade-card {
        background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 12px;
        padding: 10px; display: flex; align-items: center; gap: 9px;
      }

      .warn-pill-danger {
        background-color: #FEE2E2; color: #DC2626;
        border-radius: 10px; padding: 10px 14px;
        font-size: 13.5px; font-weight: 800;
        margin-bottom: 8px;
      }
      .warn-pill-safe {
        background-color: #DCFCE7; color: #15803D;
        border-radius: 10px; padding: 10px 14px;
        font-size: 13.5px; font-weight: 800;
        margin-bottom: 8px;
      }
      .mini-budget-box {
        background-color: #F4F7FA;
        border-radius: 10px;
        padding: 12px 10px;
        text-align: center;
        align-self: center;
        max-width: 190px;
        width: 100%;
        justify-self: end;
      }
      .forecast-split {
        display: grid;
        grid-template-columns: minmax(0, 4.5fr) minmax(150px, 1fr);
        gap: 18px;
        align-items: center;
      }
      .forecast-chart-area { min-width: 0; }
      .forecast-chart-area .shiny-plot-output { width: 100%; }

      .pattern-tbl {
        width: 100%; border-collapse: collapse; font-size: 13px; margin-top: 8px;
      }
      .pattern-tbl th {
        background-color: #F8FAFC; color: #64748B; font-weight: 700;
        padding: 10px 12px; border-top: 1px solid #E2E8F0; border-bottom: 1px solid #E2E8F0;
        text-align: right;
      }
      .pattern-tbl th:first-child { text-align: left; }
      .pattern-tbl td {
        padding: 10px 12px; border-bottom: 1px solid #F1F5F9;
        color: #1E293B; font-weight: 600; text-align: right;
      }
      .pattern-tbl td:first-child { text-align: left; font-weight: 700; }

      .comment-card {
        background: #F8FAFC; border-left: 4px solid #288D5B;
        border-radius: 10px; padding: 14px 16px; margin-bottom: 12px;
      }
      .comment-card.warn { border-left-color: #DC2626; background: #FFF5F5; }
      .comment-title { font-weight: 800; font-size: 14.5px; color: #0F172A; margin-bottom: 4px; }
      .comment-body { font-size: 13px; color: #334155; line-height: 1.55; }

      /* ===== [수정] 분석·패턴·코멘트 페이지 가독성 ===== */
      .an-kpis { display:grid; grid-template-columns:repeat(4, minmax(0,1fr)); gap:10px; margin:6px 0 14px; }
      .an-kpi { background:#F8FAFC; border:1px solid #E2E8F0; border-radius:12px; padding:10px 14px; }
      .an-kpi .lbl { font-size:11.5px; color:#64748B; font-weight:700; }
      .an-kpi .val { font-size:19px; font-weight:800; color:#0F172A; margin-top:2px; }
      .an-kpi .sub { font-size:11.5px; color:#64748B; margin-top:1px; }
      .an-kpi.bad { background:#FFF5F5; border-color:#FECACA; } .an-kpi.bad .val { color:#B91C1C; }
      .an-kpi.good { background:#F0FDF4; border-color:#BBF7D0; } .an-kpi.good .val { color:#15803D; }
      .an-row { display:grid; grid-template-columns:150px minmax(0,1fr) 170px; gap:16px; align-items:center;
                padding:12px 14px; border-radius:12px; margin-bottom:8px; background:#F8FAFC; border-left:5px solid #CBD5E1; }
      .an-row.over { border-left-color:#DC2626; background:#FFF7F7; }
      .an-row.save { border-left-color:#288D5B; }
      .an-name { font-weight:800; font-size:14px; color:#0F172A; }
      .an-sub { font-size:11.5px; color:#64748B; font-weight:600; margin-top:2px; }
      .an-bar-line { display:flex; align-items:center; gap:8px; margin:3px 0; font-size:12px; }
      .an-bar-line .who { width:26px; color:#64748B; font-weight:700; }
      .an-track { flex:1; height:9px; background:#E2E8F0; border-radius:5px; overflow:hidden; }
      .an-fill.mine { height:100%; background:#288D5B; border-radius:5px; }
      .an-fill.mine.over { background:#DC2626; }
      .an-fill.peer { height:100%; background:#3B82F6; border-radius:5px; }
      .an-bar-line .amt { width:92px; text-align:right; font-weight:700; color:#1E293B; }
      .an-badge { text-align:center; padding:7px 10px; border-radius:99px; font-size:12.5px; font-weight:800; }
      .an-badge.over { background:#FEE2E2; color:#B91C1C; }
      .an-badge.save { background:#DCFCE7; color:#166534; }
      .an-badge.even { background:#E2E8F0; color:#334155; }
      .an-legend { display:flex; gap:14px; font-size:12px; font-weight:700; margin:0 0 10px 4px; color:#475569; }
      .an-row.clickable { cursor:pointer; transition: box-shadow .15s, transform .15s; }
      .an-row.clickable:hover { box-shadow:0 3px 10px rgba(15,23,42,.10); transform:translateY(-1px); }
      .an-row.open { margin-bottom:0; border-bottom-left-radius:0; border-bottom-right-radius:0; }
      .an-caret { color:#94A3B8; font-size:12px; margin-left:6px; }
      .an-detail { background:#fff; border:1px solid #E2E8F0; border-top:none; border-radius:0 0 12px 12px; padding:14px 18px 16px; margin-bottom:10px; }
      .an-detail-head { display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:8px; margin-bottom:10px; }
      .an-detail-head .ttl { font-weight:800; font-size:14px; color:#0F172A; }
      .an-detail-head .sum { font-size:12.5px; color:#475569; font-weight:700; }
      .an-detail-chips { display:flex; gap:6px; flex-wrap:wrap; margin-bottom:10px; }
      .an-detail-chips span { background:#F1F5F9; color:#334155; font-size:12px; font-weight:700; padding:3px 10px; border-radius:99px; }
      .an-tx-wrap { max-height:260px; overflow-y:auto; border:1px solid #F1F5F9; border-radius:8px; }
      .an-tx { width:100%; border-collapse:collapse; font-size:12.5px; }
      .an-tx th { position:sticky; top:0; background:#F8FAFC; color:#64748B; font-weight:700; padding:7px 10px; text-align:left; }
      .an-tx td { padding:7px 10px; border-top:1px solid #F1F5F9; color:#1E293B; font-weight:600; }
      .an-tx th:last-child, .an-tx td:last-child { text-align:right; }
      .an-tx td.refund { color:#2563EB; }
      .pt-chips { display:grid; grid-template-columns:repeat(3, minmax(0,1fr)); gap:10px; margin:6px 0 14px; }
      .pattern-tbl tr.top-day td { background:#FEF9C3; }
      .pt-badge { display:inline-block; padding:2px 10px; border-radius:99px; font-size:12px; font-weight:800; }
      .pt-badge.on { background:#DBEAFE; color:#1D4ED8; } .pt-badge.off { background:#F1F5F9; color:#475569; }
      .pt-bar { display:inline-block; height:8px; border-radius:4px; background:#288D5B; vertical-align:middle; margin-right:8px; }
      .cm-card { display:flex; gap:14px; align-items:flex-start; background:#F8FAFC; border-left:5px solid #288D5B;
                 border-radius:12px; padding:16px 18px; margin-bottom:12px; }
      .cm-card.warn { border-left-color:#DC2626; background:#FFF7F7; }
      .cm-ico { font-size:26px; line-height:1; }
      .cm-title { font-weight:800; font-size:14px; color:#475569; }
      .cm-head { font-weight:900; font-size:19px; color:#0F172A; margin:3px 0 6px; }
      .cm-body { font-size:13.5px; color:#334155; line-height:1.6; }
      .cm-body strong { color:#0F172A; }
      @media (max-width: 1100px) { .an-kpis, .pt-chips { grid-template-columns:repeat(2, minmax(0,1fr)); } .an-row { grid-template-columns:1fr; } }

      .cfg-subcard {
        background-color: #F8FAFC; border: 1px solid #E2E8F0;
        border-radius: 12px; padding: 16px; height: 100%;
      }
      .upload-guide-box {
        background-color: #F8FAFC; border: 1px dashed #94A3B8;
        border-radius: 10px; padding: 14px 16px; margin-bottom: 14px;
      }
      .date-chip-wrap { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 10px; }
      .date-chip {
        display: inline-flex; align-items: center; padding: 4px 10px;
        border-radius: 99px; font-size: 12px; font-weight: 700;
      }
      .chip-extra { background-color: #DCFCE7; color: #166534; }
      .chip-cancel { background-color: #FEE2E2; color: #991B1B; }

      @media (max-width: 1100px) {
        .kpi-grid, .dash-two-col, .dash-bottom-grid, .forecast-split {
          grid-template-columns: 1fr;
        }
        .dash-bottom-grid .right-stack > .white-card:last-child {
          grid-column: auto;
        }
        .grade-circle { width: 62px; height: 62px; font-size: 31px; }
      }
      @media (max-width: 700px) {
        .content-area { margin-left: 0; padding: 18px 14px; }
        .left-sidebar { display: none; }
        .kpi-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 9px; }
        .kpi-card { padding: 12px; min-height: 72px; gap: 9px; }
        .kpi-icon-circle { width: 34px; height: 34px; font-size: 15px; }
        .kpi-value { font-size: 17px; }
        .dual-grade-box { grid-template-columns: minmax(0, 1fr); grid-template-rows: repeat(2, minmax(0, 1fr)); }
      }
    "))
  ),
  
  # 상단 네이비 바 (왼쪽 상단: 2026. 11. 01 - 2026. 11. 30)
  div(class = "top-navbar",
      div(class = "nav-left-group",
          div(class = "brand-title", "🎓 캠퍼스 소비노트"),
          div(class = "period-pill", "📅  2026. 11. 01 - 2026. 11. 30"),
          span(class = "sample-tag", textOutput("mode_badge", inline = TRUE))
      ),
      div(class = "nav-right-links",
          actionButton("top_dash", "📊 대시보드", class = "top-tab-btn"),
          actionButton("top_report", "분석 리포트", class = "top-tab-btn"),
          actionButton("top_pattern", "요일·주별 패턴", class = "top-tab-btn"),
          actionButton("top_settings", "설정", class = "top-tab-btn"),
          actionButton("open_input_modal", "📂 내 지출 CSV 넣기 / 초기화", class = "btn-upload-cta")
      )
  ),
  
  div(class = "layout-body",
      # 좌측 사이드바
      div(class = "left-sidebar",
          div(
            actionButton("side_home",    "🏠  홈 대시보드", class = "side-btn"),
            actionButton("side_anal",    "📊  유형·소득 비교", class = "side-btn"),
            actionButton("side_pattern", "📈  요일별 상세", class = "side-btn"),
            actionButton("side_coach",   "💬  절약 코멘트", class = "side-btn"),
            actionButton("side_hist",    "📅  지출 내역", class = "side-btn"),
            actionButton("side_conf",    "⚙  수입·등교 설정", class = "side-btn")
          ),
          div(class = "eco-box",
              div(style = "font-size:20px; margin-bottom:4px;", "🌱"),
              "또래 유형 평균과", br(),
              "내 소득 대비 소비를", br(),
              "함께 진단하는", br(),
              "캠퍼스 소비노트!", br(),
              span(style = "font-size:15px;", "◡̈")
          )
      ),
      
      # 우측 메인 콘텐츠
      div(class = "content-area",
          div(class = "welcome-row",
              div(
                h1(class = "welcome-title", textOutput("greeting_txt")),
                div(class = "welcome-sub", textOutput("welcome_sub_txt"))
              ),
              div(class = "persona-bar",
                  div(class = "persona-label", "👥 비교할 주거 유형"),
                  selectInput("student_type", label = NULL, choices = c("통학생", "자취생", "기숙사생"), selected = "통학생"),
                  conditionalPanel(
                    condition = "input.student_type == '자취생'",
                    div(class = "rent-inline-box",
                        "🏠 월세(원)",
                        numericInput("quick_rent", label = NULL, value = 310000, min = 0, step = 10000)
                    )
                  )
              )
          ),
          uiOutput("dynamic_page")
      )
  )
)

# -------------------------------------------------------------------------
# 3. Server 로직
# -------------------------------------------------------------------------
server <- function(input, output, session) {
  
  init_rent <- 310000
  init_bench <- get_peer_benchmark("통학생", init_rent)
  init_df <- create_empty_tx_df()   # [수정] 초기 화면에는 지출 내역 없음 (CSV 업로드 필요)
  
  rv <- reactiveValues(
    page = "home",
    user_name = "",   # [수정] 이름 공란 → 화면에는 "OO님"으로 표시, 설정에서 입력
    data = init_df,
    is_sample = FALSE,
    allowance = 0,      # [수정] 본인이 직접 입력 (초기값 없음)
    part_time = 0,
    income = 0,
    saving = 0,
    budget = 0,
    setup_done = FALSE, # 수입·저축·예산 입력 완료 여부
    an_sel = "",        # 비교 리포트에서 펼쳐 본 항목
    ob_step = "name",   # 온보딩 순서: name → type → rent(자취생만) → income
    ob_type = "통학생",
    monthly_rent = init_rent,
    include_rent_in_spend = FALSE,
    school_days = c("월", "화", "수", "목", "금"),   # [수정] 기본 월~금
    extra_school_dates = as.Date(character(0)),   # [수정] 공란으로 시작
    cancel_school_dates = as.Date(character(0)),  # [수정] 공란으로 시작
    bench_desc = init_bench$desc,
    peer_avg_monthly = init_bench$peer_avg_monthly,
    peer_ratios = init_bench$peer_ratios
  )
  
  observeEvent(input$quick_rent, {
    req(!is.null(input$quick_rent), !is.na(input$quick_rent))
    rv$monthly_rent <- max(0, as.numeric(input$quick_rent))
    b <- get_peer_benchmark(input$student_type, rv$monthly_rent)
    rv$bench_desc <- b$desc
    rv$peer_avg_monthly <- b$peer_avg_monthly
    rv$peer_ratios <- b$peer_ratios
  }, ignoreInit = TRUE)
  
  observeEvent(input$student_type, {
    b <- get_peer_benchmark(input$student_type, rv$monthly_rent)
    rv$bench_desc <- b$desc
    rv$peer_avg_monthly <- b$peer_avg_monthly
    rv$peer_ratios <- b$peer_ratios
  }, ignoreInit = TRUE)
  
  observeEvent(input$side_home,    { rv$page <- "home" })
  observeEvent(input$top_dash,     { rv$page <- "home" })
  observeEvent(input$side_anal,    { rv$page <- "analysis" })
  observeEvent(input$top_report,   { rv$page <- "analysis" })
  observeEvent(input$side_pattern, { rv$page <- "pattern" })
  observeEvent(input$top_pattern,  { rv$page <- "pattern" })
  observeEvent(input$side_coach,   { rv$page <- "coach" })
  observeEvent(input$side_hist,    { rv$page <- "history" })
  observeEvent(input$side_conf,    { rv$page <- "settings" })
  observeEvent(input$top_settings, { rv$page <- "settings" })
  observeEvent(input$go_school_cfg,{ rv$page <- "settings" })
  
  output$greeting_txt <- renderText({
    switch(rv$page,
           "pattern"  = "요일별 상세 지출 패턴",
           "coach"    = "절약 코멘트 & 감축 피드백",
           "analysis" = "거주 유형 & 소득 대비 비교 리포트",
           paste0("안녕하세요, ", if (nzchar(trimws(rv$user_name))) trimws(rv$user_name) else "OO", "님!")
    )
  })
  
  output$welcome_sub_txt <- renderText({
    if (nrow(rv$data) == 0) return("1단계: 지출 CSV를 올려 주세요.")
    if (!isTRUE(rv$setup_done)) return("2단계: 수입·저축·예산을 입력하면 분석이 시작돼요.")
    rent_txt <- if (input$student_type == "자취생") paste0(" · 월세 ", comma(rv$monthly_rent), "원 반영") else ""
    paste0(
      "총수입 ", comma(rv$income), "원(용돈 ", comma(rv$allowance), " + 알바 ", comma(rv$part_time), ") · ",
      "[", input$student_type, " 평균 ", comma(rv$peer_avg_monthly), "원", rent_txt, "] 기준 분석"
    )
  })
  
  output$mode_badge <- renderText({
    if (nrow(rv$data) == 0) "CSV 업로드 필요"
    else paste0("내 실제 지출 내역 (", nrow(rv$data), "건)")
  })
  
  # CSV 업로드 / 초기화 / 개별 추가 모달
  observeEvent(input$open_input_modal, {
    showModal(modalDialog(
      title = "📂 내 지출 데이터 관리 (일괄 업로드 / 초기화 / 개별 추가)",
      size = "l",
      div(style = "display:flex; justify-content:space-between; align-items:center; background:#FFF1F2; border:1px solid #FECDD3; border-radius:10px; padding:12px 16px; margin-bottom:16px;",
          div(
            strong(style = "color:#BE123C; font-size:14px;", "🧹 기존 지출 내역 전체 비우기"),
            div(style = "font-size:12px; color:#881337; margin-top:2px;",
                paste0("현재 등록된 ", nrow(rv$data), "건의 지출 내역을 삭제하고 0건에서 시작합니다."))
          ),
          div(style = "display:flex; gap:8px;",
              actionButton("btn_clear_all_modal", "전체 삭제 (0건 초기화)", class = "btn-danger btn-sm")
          )
      ),
      div(class = "upload-guide-box",
          div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:8px;",
              strong(style = "font-size:14.5px; color:#0F172A;", "📑 CSV 파일 한 번에 올리기"),
              downloadButton("download_sample_csv", "📥 표준 CSV 양식 다운로드", class = "btn-info btn-sm")
          ),
          div(style = "font-size:12.5px; color:#475569; margin-bottom:10px;",
              "필수 열: ", code("날짜"), ", ", code("카테고리"), ", ", code("금액"),
              " (선택 열: ", code("가맹점"), ", ", code("유형"), " - 결제/환불)"),
          radioButtons("upload_mode", "업로드 방식 선택:",
                       choices = c("기존 내역을 지우고 내 파일로 교체 (추천)" = "replace",
                                   "현재 내역에 파일 내용 이어 붙이기 (추가)" = "append"),
                       selected = "replace", inline = TRUE),
          fileInput("csv_upload", NULL, accept = c(".csv", "text/csv"),
                    buttonLabel = "CSV 파일 선택...", placeholder = "CSV 파일을 선택해 주세요")
      ),
      tags$details(
        tags$summary(style = "cursor:pointer; font-weight:700; color:#334155; font-size:13.5px; margin-bottom:10px;",
                     "➕ 지출 내역 1건씩 직접 입력하기"),
        fluidRow(
          column(4, dateInput("in_date", "날짜", value = as.Date("2026-11-25"))),
          column(4, selectInput("in_cat", "카테고리", choices = c("식사", "생활용품", "교통", "카페·간식", "문화·여가", "쇼핑·미용", "기타", "미분류"))),
          column(4, selectInput("in_type", "거래 유형", choices = c("결제", "환불")))
        ),
        fluidRow(
          column(6, textInput("in_store", "가맹점명", placeholder = "예: 학생식당 / 카페")),
          column(6, numericInput("in_amt", "금액 (원)", value = 10000, step = 1000))
        ),
        actionButton("btn_add_row", "1건 추가하기", class = "btn-success btn-sm")
      ),
      footer = modalButton("닫기")
    ))
  })
  
  observeEvent(input$open_input_modal_empty, {
    showModal(modalDialog(
      title = "📂 CSV 파일로 지출 내역 올리기", size = "l",
      div(class = "upload-guide-box",
          div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:8px;",
              strong(style = "font-size:14.5px; color:#0F172A;", "📑 CSV 파일 올리기"),
              downloadButton("download_sample_csv", "📥 표준 CSV 양식 다운로드", class = "btn-info btn-sm")
          ),
          div(style = "font-size:12.5px; color:#475569; margin-bottom:10px;",
              "필수 열: ", code("날짜"), ", ", code("카테고리"), ", ", code("금액"),
              " (선택 열: ", code("가맹점"), ", ", code("유형"), " - 결제/환불)"),
          radioButtons("upload_mode", "업로드 방식 선택:",
                       choices = c("기존 내역을 지우고 내 파일로 교체 (추천)" = "replace",
                                   "현재 내역에 파일 내용 이어 붙이기 (추가)" = "append"),
                       selected = "replace", inline = TRUE),
          fileInput("csv_upload", NULL, accept = c(".csv", "text/csv"),
                    buttonLabel = "CSV 파일 선택...", placeholder = "CSV 파일을 선택해 주세요")
      ),
      footer = modalButton("닫기")
    ))
  })
  
  output$download_sample_csv <- downloadHandler(
    filename = function() paste0("캠퍼스소비노트_지출양식_", Sys.Date(), ".csv"),
    content = function(file) {
      sample_out <- data.frame(
        날짜 = c("2026-11-01", "2026-11-02", "2026-11-03", "2026-11-04"),
        가맹점 = c("학생식당", "카페", "시내버스", "생협"),
        카테고리 = c("식사", "카페·간식", "교통", "식사"),
        유형 = c("결제", "결제", "결제", "결제"),
        금액 = c(6500, 4500, 1500, 3000),
        stringsAsFactors = FALSE
      )
      write.csv(sample_out, file, row.names = FALSE, fileEncoding = "CP949")
    }
  )
  
  observeEvent(input$btn_clear_all_modal, {
    rv$data <- create_empty_tx_df(); rv$is_sample <- FALSE; removeModal()
  })
  observeEvent(input$btn_clear_all_hist, {
    rv$data <- create_empty_tx_df(); rv$is_sample <- FALSE
  })
  observeEvent(input$btn_add_row, {
    req(input$in_amt > 0)
    new_r <- data.frame(
      날짜 = as.Date(input$in_date),
      가맹점 = ifelse(input$in_store == "", input$in_cat, input$in_store),
      카테고리 = input$in_cat,
      유형 = input$in_type,
      금액 = as.numeric(input$in_amt),
      stringsAsFactors = FALSE
    )
    rv$data <- rbind(new_r, rv$data); rv$is_sample <- FALSE; removeModal()
  })
  
  observeEvent(input$csv_upload, {
    req(input$csv_upload)
    path <- input$csv_upload$datapath
    df <- tryCatch(read.csv(path, fileEncoding = "CP949", stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
    if (is.null(df) || !all(c("날짜", "카테고리", "금액") %in% trimws(names(df)))) {
      df <- tryCatch(read.csv(path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
    }
    if (!is.null(df) && all(c("날짜", "카테고리", "금액") %in% trimws(names(df)))) {
      names(df) <- trimws(names(df))
      if (!"가맹점" %in% names(df)) df$가맹점 <- df$카테고리
      if (!"유형" %in% names(df)) df$유형 <- "결제"
      df$날짜 <- as.Date(parse_date_time(as.character(df$날짜), orders = c("ymd", "Ymd", "Y.m.d", "Y/m/d")))
      df$금액 <- as.numeric(gsub("[^0-9.-]", "", as.character(df$금액)))
      df$유형 <- ifelse(trimws(as.character(df$유형)) == "환불", "환불", "결제")
      df <- df %>% filter(!is.na(날짜), !is.na(금액))
      clean_df <- df[, c("날짜", "가맹점", "카테고리", "유형", "금액")]
      if (input$upload_mode == "replace") rv$data <- clean_df %>% arrange(desc(날짜))
      else rv$data <- rbind(clean_df, rv$data) %>% arrange(desc(날짜))
      rv$is_sample <- FALSE
      removeModal()
    }
  })
  
  # -------------------------------------------------------------------------
  # 핵심 분석 연산 (또래 유형 비교 + 소득 대비 비교 + 요일/등교 패턴)
  # -------------------------------------------------------------------------
  stats <- reactive({
    df <- rv$data
    if (nrow(df) > 0) {
      df <- df %>% mutate(순금액 = ifelse(유형 == "환불", -금액, 금액))
    } else {
      df <- df %>% mutate(순금액 = numeric())
    }
    
    rent_add <- if (input$student_type == "자취생" && isTRUE(rv$include_rent_in_spend)) rv$monthly_rent else 0
    net_spend <- sum(df$순금액, na.rm = TRUE) + rent_add
    tx_count <- sum(df$유형 == "결제", na.rm = TRUE)
    
    spend_income_ratio <- round(net_spend / max(rv$income, 1) * 100, 1)
    saving_income_ratio <- round(rv$saving / max(rv$income, 1) * 100, 1)
    income_grade <- calc_grade_from_ratio(net_spend / max(rv$income * 0.70, 1))
    
    peer_avg <- rv$peer_avg_monthly
    peer_ratio <- net_spend / max(peer_avg, 1)
    peer_grade <- calc_grade_from_ratio(peer_ratio)
    peer_diff_amt <- net_spend - peer_avg
    peer_diff_pct <- round(peer_diff_amt / max(peer_avg, 1) * 100, 1)
    
    # ── [수정] 왼쪽 카드: 내 지출 '전체'를 항목별로 100% 반영 ─────────────────
    # 기본 항목 + 실제 입력된 모든 카테고리 + 월세(자취생)를 포함해 합계가 순소비와 일치
    base_cats <- c("식사", "생활용품", "교통", "카페·간식", "문화·여가", "쇼핑·미용", "기타", "미분류")
    extra_cats <- setdiff(unique(df$카테고리), base_cats)
    all_cats <- c(base_cats, extra_cats)
    
    cat_df <- df %>%
      group_by(카테고리) %>%
      summarise(금액 = sum(순금액), .groups = "drop") %>%
      right_join(data.frame(카테고리 = all_cats, stringsAsFactors = FALSE), by = "카테고리") %>%
      mutate(금액 = ifelse(is.na(금액), 0, 금액))
    
    if (rent_add > 0) {
      cat_df <- bind_rows(cat_df, data.frame(카테고리 = "월세", 금액 = rent_add, stringsAsFactors = FALSE))
    }
    
    cat_df <- cat_df %>%
      mutate(비중 = if (net_spend > 0) round(금액 / net_spend * 100, 1) else 0) %>%
      arrange(desc(금액))
    
    # ── [수정] 오른쪽 카드: 6개 비교항목으로 묶되, 분류되지 않은 지출도 누락 없이 포함 ──
    get_amt <- function(cats) sum(df$순금액[df$카테고리 %in% cats], na.rm = TRUE)
    peer_r <- rv$peer_ratios
    map_list <- list(
      "식비" = c("식사", "식비"),
      "교통비" = c("교통", "교통비"),
      "여가비" = c("문화·여가", "카페·간식", "여가·오락", "술·유흥"),
      "생활용품비" = c("생활용품", "편의점", "마트", "통신비", "학업·자격증", "구독·기타"),
      "의류·미용비" = c("쇼핑·미용", "쇼핑", "미용"),
      "기타·공과금" = c("기타", "미분류", "공과금")
    )
    my_6 <- vapply(map_list, get_amt, numeric(1))
    my_6["기타·공과금"] <- my_6["기타·공과금"] + rent_add
    # 어느 그룹에도 속하지 않은 카테고리는 기타·공과금으로 합산 (총합 = 순소비)
    leftover <- net_spend - sum(my_6)
    my_6["기타·공과금"] <- my_6["기타·공과금"] + leftover
    
    detail_tbl <- data.frame(
      비교항목 = names(peer_r),
      유형평균지출 = round(peer_avg * (as.numeric(peer_r) / 100), 0),
      내지출액 = as.numeric(my_6),
      유형평균비중 = as.numeric(peer_r),
      stringsAsFactors = FALSE
    ) %>%
      mutate(
        평균대비차액 = 내지출액 - 유형평균지출,
        내비중 = if (net_spend > 0) round(내지출액 / net_spend * 100, 1) else 0,
        소득대비비중 = round(내지출액 / max(rv$income, 1) * 100, 1),
        진단 = case_when(
          평균대비차액 > 0 ~ paste0("⚠️ 과소비 (+", comma(평균대비차액), "원 초과)"),
          평균대비차액 < -3000 ~ paste0("✅ 절약 (-", comma(abs(평균대비차액)), "원 절약)"),
          TRUE ~ "👍 평균 수준"
        )
      )
    
    nov_dates <- seq(as.Date("2026-11-01"), as.Date("2026-11-30"), by = "day")
    dow_names <- c("월", "화", "수", "목", "금", "토", "일")
    cal_df <- data.frame(
      날짜 = nov_dates,
      요일 = factor(dow_names[wday(nov_dates, week_start = 1)], levels = dow_names)
    ) %>%
      mutate(
        정기등교 = as.character(요일) %in% rv$school_days,
        추가등교 = 날짜 %in% as.Date(rv$extra_school_dates),
        등교취소 = 날짜 %in% as.Date(rv$cancel_school_dates),
        실제등교 = (정기등교 | 추가등교) & !등교취소,
        등교여부 = ifelse(실제등교, "등교일", "비등교일")
      )
    
    tx_join <- df %>% left_join(cal_df, by = "날짜")
    
    dow_tbl <- cal_df %>%
      group_by(요일) %>%
      summarise(
        일수 = n(),
        등교일수 = sum(실제등교),
        구분 = ifelse(등교일수 > 0, "등교일", "비등교일"),
        .groups = "drop"
      ) %>%
      left_join(
        tx_join %>% group_by(요일) %>% summarise(
          결제건수 = sum(유형 == "결제"),
          총지출 = sum(순금액),
          식비지출 = sum(순금액[카테고리 == "식사"]),
          여가지출 = sum(순금액[카테고리 %in% c("카페·간식", "문화·여가")]),
          .groups = "drop"
        ),
        by = "요일"
      ) %>%
      mutate(
        across(c(결제건수, 총지출, 식비지출, 여가지출), ~ifelse(is.na(.), 0, .)),
        일평균지출 = ifelse(일수 > 0, round(총지출 / 일수, 0), 0)
      )
    
    school_tbl <- cal_df %>%
      group_by(구분 = 등교여부) %>%
      summarise(일수 = n(), .groups = "drop") %>%
      left_join(
        tx_join %>% group_by(구분 = 등교여부) %>% summarise(
          결제건수 = sum(유형 == "결제"),
          총지출 = sum(순금액),
          .groups = "drop"
        ),
        by = "구분"
      ) %>%
      mutate(
        across(c(결제건수, 총지출), ~ifelse(is.na(.), 0, .)),
        일평균 = ifelse(일수 > 0, round(총지출 / 일수, 0), 0)
      )
    
    daily_cum <- cal_df %>%
      left_join(tx_join %>% group_by(날짜) %>% summarise(일지출 = sum(순금액), .groups = "drop"), by = "날짜") %>%
      mutate(일지출 = ifelse(is.na(일지출), 0, 일지출), 누적지출 = cumsum(일지출))
    
    over_items <- detail_tbl %>% filter(평균대비차액 > 0)
    top_dow <- dow_tbl %>% arrange(desc(일평균지출)) %>% slice(1)
    
    list(
      net_spend = net_spend,
      tx_count = tx_count,
      spend_income_ratio = spend_income_ratio,
      saving_income_ratio = saving_income_ratio,
      income_grade = income_grade,
      peer_ratio = peer_ratio,
      peer_grade = peer_grade,
      peer_diff_amt = peer_diff_amt,
      peer_diff_pct = peer_diff_pct,
      cat_df = cat_df,
      tx_df = df,
      map_list = map_list,
      rent_included = rent_add,
      detail_tbl = detail_tbl,
      dow_tbl = dow_tbl,
      school_tbl = school_tbl,
      daily_cum = daily_cum,
      over_items = over_items,
      top_dow = top_dow
    )
  })
  
  # -------------------------------------------------------------------------
  # 페이지 렌더링
  # -------------------------------------------------------------------------
  # [수정] 시작 순서 안내 (1 CSV → 2 수입·저축·예산 → 3 분석 보기)
  step_bar <- function(active) {
    mk <- function(n, label) {
      st_cls <- if (n < active) "background:#288D5B; color:#fff;" else if (n == active) "background:#162E4D; color:#fff;" else "background:#E2E8F0; color:#64748B;"
      div(style = "display:flex; align-items:center; gap:7px; font-size:13px; font-weight:700; color:#334155;",
          span(style = paste0("width:24px; height:24px; border-radius:50%; display:inline-flex; align-items:center; justify-content:center; font-size:12px; ", st_cls),
               if (n < active) "✓" else n),
          label)
    }
    div(style = "display:flex; justify-content:center; gap:22px; flex-wrap:wrap; margin-bottom:22px;",
        mk(1, "지출 CSV"), mk(2, "내 정보"), mk(3, "수입·저축·예산"), mk(4, "분석 보기"))
  }
  
  output$dynamic_page <- renderUI({
    # [수정] CSV(지출 내역)가 없으면 분석 화면 대신 업로드 안내를 표시
    if (nrow(rv$data) == 0 && rv$page %in% c("home", "analysis", "pattern", "coach")) {
      return(
        div(class = "white-card", style = "text-align:center; padding:56px 24px; max-width:640px; margin:40px auto;",
            step_bar(1),
            div(style = "font-size:44px; margin-bottom:10px;", "📂"),
            div(class = "card-hdr", style = "justify-content:center;", "소비 분석을 시작하려면 CSV 파일이 필요해요"),
            div(class = "card-desc", style = "margin:8px 0 18px;",
                "카드·계좌 지출 내역을 CSV로 올리면 항목별 비중, 유형 평균 비교, 요일 패턴을 자동으로 분석합니다.",
                tags$br(), "필수 열: 날짜, 카테고리, 금액 (선택: 가맹점, 유형)"),
            actionButton("open_input_modal_empty", "📂 내 지출 CSV 넣기", class = "btn-upload-cta"),
            div(style = "font-size:12px; color:#94A3B8; margin-top:14px;",
                "CSV를 올린 뒤 이름 → 거주 유형 → 월세(자취생) → 수입·저축·예산 순서로 한 가지씩 물어봅니다.")
        )
      )
    }
    # [수정] 순차 온보딩: 이름 → 거주 유형 → 월세(자취생) → 수입·저축·예산 (한 화면에 한 가지씩)
    if (!isTRUE(rv$setup_done) && rv$page %in% c("home", "analysis", "coach")) {
      wrap <- function(active, ...) {
        div(class = "white-card", style = "padding:32px 28px; max-width:560px; margin:30px auto; text-align:center;", step_bar(active), ...)
      }
      btns <- function(back = NULL, next_id, next_lbl = "다음", extra = NULL) {
        div(style = "margin-top:16px; display:flex; justify-content:center; gap:8px; align-items:center;",
            if (!is.null(back)) actionButton(back, "이전", class = "btn-default"),
            actionButton(next_id, next_lbl, class = "btn-primary"),
            extra)
      }
      step <- rv$ob_step
      if (step == "name") {
        return(wrap(2,
          div(style = "font-size:40px;", "👋"),
          div(class = "card-hdr", style = "justify-content:center; margin-top:6px;", "먼저, 이름을 알려 주세요"),
          div(class = "card-desc", style = "margin:6px 0 14px;", paste0("지출 ", nrow(rv$data), "건이 등록되었어요. 이름은 인사말에만 쓰이고 건너뛰어도 괜찮아요.")),
          div(style = "max-width:300px; margin:0 auto;", textInput("ob_name", NULL, value = rv$user_name, placeholder = "예: 홍길동")),
          btns(NULL, "ob_name_next", "다음", actionButton("ob_name_skip", "건너뛰기", class = "btn-link"))
        ))
      } else if (step == "type") {
        return(wrap(2,
          div(style = "font-size:40px;", "🏠"),
          div(class = "card-hdr", style = "justify-content:center; margin-top:6px;", "어디에서 지내고 있나요?"),
          div(class = "card-desc", style = "margin:6px 0 14px;", "같은 유형의 평균 지출과 비교하는 데 사용됩니다."),
          div(style = "display:inline-block; text-align:left;",
              radioButtons("ob_type", NULL,
                           choices = c("🚌 통학생 (집에서 통학)" = "통학생", "🏢 자취생 (월세·공과금 부담)" = "자취생", "🏫 기숙사생 (교내 기숙사)" = "기숙사생"),
                           selected = rv$ob_type)),
          btns("ob_type_back", "ob_type_next")
        ))
      } else if (step == "rent") {
        return(wrap(2,
          div(style = "font-size:40px;", "💸"),
          div(class = "card-hdr", style = "justify-content:center; margin-top:6px;", "한 달 월세는 얼마인가요?"),
          div(class = "card-desc", style = "margin:6px 0 14px;", "자취생 평균 비교에 월세가 함께 반영됩니다."),
          div(style = "max-width:300px; margin:0 auto;", numericInput("ob_rent", NULL, value = isolate(rv$monthly_rent), min = 0, step = 10000)),
          btns("ob_rent_back", "ob_rent_next")
        ))
      } else {
        return(wrap(3,
          div(style = "font-size:40px;", "💰"),
          div(class = "card-hdr", style = "justify-content:center; margin-top:6px;", "이번 달 수입·저축·예산을 입력해 주세요"),
          div(class = "card-desc", style = "margin:6px 0 14px;", "소득 대비 소비 등급 계산에 필요합니다."),
          div(style = "text-align:left;",
              fluidRow(
                column(6, numericInput("setup_allowance", "월 용돈 (원)", value = NA, min = 0, step = 10000)),
                column(6, numericInput("setup_part_time", "월 아르바이트 수입 (원)", value = NA, min = 0, step = 10000))
              ),
              fluidRow(
                column(6, numericInput("setup_saving", "월 저축액 (원)", value = NA, min = 0, step = 10000)),
                column(6, numericInput("setup_budget", "개인 예산 (원, 비우면 수입−저축)", value = NA, min = 0, step = 10000))
              )),
          btns("ob_income_back", "btn_setup_save", "저장하고 분석 보기", actionButton("btn_setup_later", "나중에 입력", class = "btn-link"))
        ))
      }
    }
    
    st <- stats()
    
    if (rv$page == "home") {
      tagList(
        # 상단 4개 KPI 카드 (결제 건수는 총수입 카드 옆에 작게 표시)
        div(class = "kpi-grid",
            div(class = "kpi-card",
                div(class = "kpi-icon-circle", "💳"),
                div(
                  div(class = "kpi-label", "순소비 (내 지출)"),
                  div(class = "kpi-value", paste0(comma(st$net_spend), "원"))
                )
            ),
            div(class = "kpi-card",
                div(class = "kpi-icon-circle", "🐷"),
                div(
                  div(class = "kpi-label", "저축"),
                  div(class = "kpi-value", paste0(comma(rv$saving), "원"))
                )
            ),
            div(class = "kpi-card",
                div(class = "kpi-icon-circle", "💰"),
                div(
                  div(class = "kpi-label-row",
                      span(class = "kpi-label", "총수입 (용돈+알바)"),
                      span(class = "kpi-sub-pill", paste0("결제 ", st$tx_count, "건"))
                  ),
                  div(class = "kpi-value", paste0(comma(rv$income), "원"))
                )
            ),
            div(class = "kpi-card",
                div(class = "kpi-icon-circle", "🧮"),
                div(
                  div(class = "kpi-label", "개인 예산"),
                  div(class = "kpi-value", paste0(comma(rv$budget), "원"))
                )
            )
        ),
        
        # 상단 2열 사각 카드 그리드
        div(class = "dash-two-col",
            div(class = "white-card",
                div(
                  div(class = "card-hdr", "📊 어느 항목에 가장 많이 썼을까?"),
                  div(class = "card-desc", paste0("순소비 ", comma(st$net_spend), "원 = 100% · 항목별 지출 비중", if (st$rent_included > 0) paste0(" (월세 ", comma(st$rent_included), "원 포함)") else "")),
                  uiOutput("ui_cat_bars")
                ),
                div(class = "card-foot",
                    span(paste0(input$student_type, " 평균(", comma(rv$peer_avg_monthly), "원) 기준 비교")),
                    span("1 / 4")
                )
            ),
            div(class = "white-card",
                div(
                  div(style = "display:flex; justify-content:space-between; align-items:center;",
                      div(class = "card-hdr", paste0("👥 ", input$student_type, " 평균 지출과 어디서 차이가 날까?")),
                      span(style = "font-size:12px; font-weight:700;",
                           span(style = "color:#288D5B;", "■ 내 지출  "),
                           span(style = "color:#3B82F6;", paste0("■ ", input$student_type, " 평균"))
                      )
                  ),
                  div(class = "card-desc", rv$bench_desc),
                  plotOutput("plot_peer_bar", height = "215px")
                ),
                div(class = "card-foot",
                    span("주거 유형 변경 시 비교 기준 평균이 자동 갱신됩니다."),
                    span("2 / 4")
                )
            )
        ),
        
        # 하단 사각 카드 그리드 (좌측 요일별 카드 + 우측 수입/등급/과소비예측 스택)
        div(class = "dash-bottom-grid",
            div(class = "white-card",
                div(
                  div(class = "card-hdr", "📅 요일별 평균 지출"),
                  div(class = "card-desc", "정기·추가 등교일 및 등교 취소일 설정 자동 반영"),
                  uiOutput("ui_dow_bars"),
                  uiOutput("ui_school_split")
                ),
                div(class = "card-foot",
                    span(paste0("가장 높은 요일: ", st$top_dow$요일, "요일 (", comma(st$top_dow$일평균지출), "원)")),
                    span("3 / 4")
                )
            ),
            
            div(class = "right-stack",
                div(class = "right-top-pair",
                    div(class = "white-card",
                        div(
                          div(class = "card-hdr", "💰 수입 구성"),
                          div(class = "card-desc", "용돈 + 아르바이트 = 총수입 대비 비율"),
                          div(style = "font-size:23px; font-weight:900; color:#0F172A; margin-bottom:6px;",
                              paste0(comma(rv$income), "원")),
                          plotOutput("plot_income_donut", height = "155px")
                        ),
                        div(class = "card-foot",
                            span(paste0("소비 ", st$spend_income_ratio, "% · 저축 ", st$saving_income_ratio, "%")),
                            span("")
                        )
                    ),
                    div(class = "white-card grade-feature-card",
                        div(class = "card-hdr", "🏆 이번 달 소비등급"),
                        div(class = "card-desc", "또래 지출과 소득 대비 소비를 확인해요."),
                        div(class = "dual-grade-box",
                            div(class = "mini-grade-card",
                                div(class = paste0("grade-circle grade-", st$peer_grade), st$peer_grade),
                                div(
                                  div(class = "grade-caption", "또래 평균"),
                                  div(class = "grade-result", paste0(st$peer_grade, "등급")),
                                  div(style = "font-size:12px; color:#475569; margin-top:3px;",
                                      paste0(ifelse(st$peer_diff_amt >= 0, "+", ""), comma(st$peer_diff_amt), "원")),
                                  div(style = "font-size:11px; color:#64748B;", paste0("평균의 ", round(st$peer_ratio * 100, 1), "%"))
                                )
                            ),
                            div(class = "mini-grade-card",
                                div(class = paste0("grade-circle grade-", st$income_grade), st$income_grade),
                                div(
                                  div(class = "grade-caption", "소득 대비"),
                                  div(class = "grade-result", paste0(st$income_grade, "등급")),
                                  div(style = "font-size:12px; color:#475569; margin-top:3px;", paste0("소비율 ", st$spend_income_ratio, "%")),
                                  div(style = "font-size:11px; color:#64748B;", "소득의 70% 기준")
                                )
                            )
                        ),
                        div(class = "grade-note",
                            if (nrow(st$over_items) > 0)
                              paste0("평균보다 지출이 높은 항목: ", paste(st$over_items$비교항목, collapse = ", "))
                            else "또래 평균보다 높은 지출 항목이 없습니다. 현재 소비 흐름을 유지해 보세요."
                        )
                    )
                ),
                
                div(class = "white-card",
                    div(
                      div(class = "card-hdr", paste0("📈 소비 추이 · ", input$student_type, " 평균 비교")),
                      div(class = "forecast-split",
                          div(class = "forecast-chart-area",
                            div(class = if (st$peer_ratio > 0.9) "warn-pill-danger" else "warn-pill-safe",
                                if (st$peer_ratio > 0.9) "지출 주의" else "안정 관리"
                            ),
                            div(style = "font-size:13px; color:#475569; margin-bottom:8px;",
                                paste0("현재 순소비 ", comma(st$net_spend), "원 · ", input$student_type,
                                       " 평균의 ", round(st$peer_ratio * 100, 1), "%")),
                            plotOutput("plot_forecast_line", height = "230px")
                          ),
                          div(class = "mini-budget-box",
                              div(style = "font-size:12px; color:#64748B; font-weight:700;", paste0(input$student_type, " 평균")),
                              div(style = "font-size:19px; font-weight:900; color:#0F172A; margin:5px 0;",
                                  paste0(comma(rv$peer_avg_monthly), "원")),
                              div(style = "font-size:14px; font-weight:800; color:#1E3A8A;",
                                  paste0(round(st$peer_ratio * 100, 1), "%"))
                          )
                      )
                    ),
                    div(class = "card-foot",
                        span("2026년 11월(30일) 기준 누적 추이"),
                        span("4 / 4")
                    )
                )
            )
        )
      )
    } else if (rv$page == "analysis") {
      div(class = "white-card",
          div(class = "card-hdr", paste0("📋 ", input$student_type, " 평균 대비 내 소비 비교")),
          div(class = "card-desc",
              paste0("내 순소비 ", comma(st$net_spend), "원 · ", input$student_type, " 평균 ", comma(rv$peer_avg_monthly), "원 · 총수입 ", comma(rv$income), "원")),
          uiOutput("ui_analysis_report")
      )
    } else if (rv$page == "pattern") {
      div(class = "white-card",
          div(class = "card-hdr", "📅 요일별 평균·총 지출 및 식비·여가 패턴"),
          div(class = "card-desc", "요일별 일평균 지출과 등교일/비등교일 차이"),
          uiOutput("ui_pattern_detail_tbl")
      )
    } else if (rv$page == "coach") {
      div(class = "white-card",
          div(class = "card-hdr", "💬 소비 진단 및 줄이면 좋은 항목 코멘트"),
          div(class = "card-desc", "요일별 소비 패턴, 또래 유형 평균, 그리고 용돈·알바 소득 대비 균형을 바탕으로 생성한 피드백입니다."),
          uiOutput("ui_coach_comments")
      )
    } else if (rv$page == "history") {
      div(class = "white-card",
          div(style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:12px;",
              div(class = "card-hdr", paste0("📅 지출 내역 전체 보기 (총 ", nrow(rv$data), "건)")),
              actionButton("btn_clear_all_hist", "전체 삭제", class = "btn-danger btn-sm")
          ),
          DTOutput("tbl_history")
      )
    } else if (rv$page == "settings") {
      tagList(
        fluidRow(
          column(6,
                 div(class = "cfg-subcard",
                     h4(style = "font-weight:800; margin-top:0;", "🙋 내 정보"),
                     textInput("cfg_name", "이름 (비워두면 'OO님'으로 표시)", value = rv$user_name, placeholder = "예: 홍길동"),
                     hr(),
                     h4(style = "font-weight:800; margin-top:0;", "💰 용돈 · 아르바이트 · 저축 · 월세 설정"),
                     numericInput("cfg_allowance", "월 용돈 (원)", value = rv$allowance, min = 0, step = 10000),
                     numericInput("cfg_part_time", "월 아르바이트 수입 (원)", value = rv$part_time, min = 0, step = 10000),
                     numericInput("cfg_saving", "월 저축액 (원)", value = rv$saving, min = 0, step = 10000),
                     numericInput("cfg_budget", "개인 예산 (원)", value = rv$budget, min = 0, step = 10000),
                     hr(),
                     h5(style = "font-weight:800; color:#1E3A8A;", "🏠 자취생 월세 설정"),
                     numericInput("cfg_rent", "월세 (원)", value = rv$monthly_rent, min = 0, step = 10000),
                     checkboxInput("cfg_inc_rent", "순소비에 월세 포함", value = rv$include_rent_in_spend),
                     br(),
                     actionButton("btn_save_cfg", "설정 저장하기", class = "btn-primary")
                 )
          ),
          column(6,
                 div(class = "cfg-subcard",
                     h4(style = "font-weight:800; margin-top:0;", "🏫 정기 등교 요일 및 일정 예외 설정"),
                     checkboxGroupInput("cfg_school_days", "정기 등교 요일",
                                        choices = c("월", "화", "수", "목", "금", "토", "일"),
                                        selected = rv$school_days, inline = TRUE),
                     dateInput("cfg_extra_dt", "추가 등교일 (토·일 등 수업 있는 날)", value = NA, min = "2026-11-01", max = "2026-11-30"),
                     actionButton("btn_add_extra", "추가 등교일 반영", class = "btn-default btn-sm"),
                     actionButton("btn_clear_extra", "전체 지우기", class = "btn-link btn-sm"),
                     uiOutput("ui_extra_chips"),
                     hr(),
                     dateInput("cfg_cancel_dt", "등교 취소일 (휴강·공휴일 등)", value = NA, min = "2026-11-01", max = "2026-11-30"),
                     actionButton("btn_add_cancel", "등교 취소일 반영", class = "btn-default btn-sm"),
                     actionButton("btn_clear_cancel", "전체 지우기", class = "btn-link btn-sm"),
                     uiOutput("ui_cancel_chips")
                 )
          )
        )
      )
    }
  })
  
  # 거주 유형 반영 (상단 비교 유형 선택 + 비교 평균)
  apply_housing <- function(type) {
    rv$ob_type <- type
    updateSelectInput(session, "student_type", selected = type)
    b <- get_peer_benchmark(type, rv$monthly_rent)
    rv$bench_desc <- b$desc
    rv$peer_avg_monthly <- b$peer_avg_monthly
    rv$peer_ratios <- b$peer_ratios
  }
  observeEvent(input$ob_name_next, {
    rv$user_name <- if (is.null(input$ob_name)) "" else trimws(input$ob_name)
    rv$ob_step <- "type"
  })
  observeEvent(input$ob_name_skip, { rv$ob_step <- "type" })
  observeEvent(input$ob_type_back, { rv$ob_step <- "name" })
  observeEvent(input$ob_type_next, {
    type <- if (is.null(input$ob_type)) "통학생" else input$ob_type
    apply_housing(type)
    rv$ob_step <- if (type == "자취생") "rent" else "income"
  })
  observeEvent(input$ob_rent_back, { rv$ob_step <- "type" })
  observeEvent(input$ob_rent_next, {
    if (!is.null(input$ob_rent) && !is.na(input$ob_rent)) {
      rv$monthly_rent <- max(0, as.numeric(input$ob_rent))
      updateNumericInput(session, "quick_rent", value = rv$monthly_rent)
    }
    apply_housing("자취생")
    rv$ob_step <- "income"
  })
  observeEvent(input$ob_income_back, {
    rv$ob_step <- if (identical(rv$ob_type, "자취생")) "rent" else "type"
  })
  
  observeEvent(input$btn_setup_save, {
    nz <- function(x) if (is.null(x) || is.na(x)) 0 else max(0, as.numeric(x))
    rv$allowance <- nz(input$setup_allowance)
    rv$part_time <- nz(input$setup_part_time)
    rv$income    <- rv$allowance + rv$part_time
    rv$saving    <- nz(input$setup_saving)
    rv$budget    <- if (is.null(input$setup_budget) || is.na(input$setup_budget)) max(0, rv$income - rv$saving) else nz(input$setup_budget)
    if (rv$income <= 0) {
      showNotification("용돈 또는 아르바이트 수입을 입력해 주세요.", type = "warning", duration = 4)
      return()
    }
    rv$setup_done <- TRUE
    showNotification("저장되었습니다. 분석을 시작합니다!", type = "message", duration = 3)
  })
  observeEvent(input$btn_setup_later, {
    rv$page <- "settings"
    showNotification("[설정] 페이지에서 수입·저축·예산을 입력할 수 있어요.", type = "message", duration = 4)
  })
  
  observeEvent(input$btn_save_cfg, {
    rv$user_name <- if (is.null(input$cfg_name)) "" else trimws(input$cfg_name)
    rv$allowance <- max(0, as.numeric(input$cfg_allowance))
    rv$part_time <- max(0, as.numeric(input$cfg_part_time))
    rv$income    <- rv$allowance + rv$part_time
    rv$setup_done <- rv$income > 0   # 수입이 입력되면 분석 화면 활성화
    rv$saving    <- max(0, as.numeric(input$cfg_saving))
    rv$budget    <- max(0, as.numeric(input$cfg_budget))
    rv$monthly_rent <- max(0, as.numeric(input$cfg_rent))
    rv$include_rent_in_spend <- isTRUE(input$cfg_inc_rent)
    if (!is.null(input$cfg_school_days)) rv$school_days <- input$cfg_school_days
    b <- get_peer_benchmark(input$student_type, rv$monthly_rent)
    rv$bench_desc <- b$desc
    rv$peer_avg_monthly <- b$peer_avg_monthly
    rv$peer_ratios <- b$peer_ratios
    showNotification("수입·예산·등교 설정이 반영되었습니다!", type = "message", duration = 3)
  })
  
  # [수정] 정기 등교 요일: 체크 즉시 반영 (모두 해제도 가능)
  observeEvent(input$cfg_school_days, {
    rv$school_days <- input$cfg_school_days
  }, ignoreNULL = FALSE, ignoreInit = TRUE)
  
  observeEvent(input$btn_add_extra, {
    req(input$cfg_extra_dt)
    dt <- as.Date(input$cfg_extra_dt)
    if (!(dt %in% rv$extra_school_dates)) rv$extra_school_dates <- sort(c(rv$extra_school_dates, dt))
    updateDateInput(session, "cfg_extra_dt", value = NA)
  })
  
  observeEvent(input$btn_add_cancel, {
    req(input$cfg_cancel_dt)
    dt <- as.Date(input$cfg_cancel_dt)
    if (!(dt %in% rv$cancel_school_dates)) rv$cancel_school_dates <- sort(c(rv$cancel_school_dates, dt))
    updateDateInput(session, "cfg_cancel_dt", value = NA)
  })
  
  observeEvent(input$btn_clear_extra,  { rv$extra_school_dates  <- as.Date(character(0)) })
  observeEvent(input$btn_clear_cancel, { rv$cancel_school_dates <- as.Date(character(0)) })
  
  # 날짜 칩의 × 클릭 시 개별 삭제
  observeEvent(input$rm_extra_date, {
    rv$extra_school_dates <- rv$extra_school_dates[as.character(rv$extra_school_dates) != input$rm_extra_date]
  })
  observeEvent(input$rm_cancel_date, {
    rv$cancel_school_dates <- rv$cancel_school_dates[as.character(rv$cancel_school_dates) != input$rm_cancel_date]
  })
  
  make_chip <- function(d, cls, sign, input_id) {
    span(class = paste("date-chip", cls), paste0(sign, " ", d, " "),
         tags$a(href = "#", style = "margin-left:4px; text-decoration:none; color:inherit; font-weight:900;",
                title = "삭제",
                onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", input_id, d),
                "×"))
  }
  
  output$ui_extra_chips <- renderUI({
    if (length(rv$extra_school_dates) == 0) return(NULL)
    div(class = "date-chip-wrap",
        lapply(as.character(rv$extra_school_dates), function(d) make_chip(d, "chip-extra", "+", "rm_extra_date"))
    )
  })
  
  output$ui_cancel_chips <- renderUI({
    if (length(rv$cancel_school_dates) == 0) return(NULL)
    div(class = "date-chip-wrap",
        lapply(as.character(rv$cancel_school_dates), function(d) make_chip(d, "chip-cancel", "-", "rm_cancel_date"))
    )
  })
  
  output$ui_cat_bars <- renderUI({
    st <- stats()
    cd <- st$cat_df %>% filter(금액 > 0) %>% arrange(desc(금액))
    # [수정] 상위 8개만 표시: 상위 7개 + 나머지 합산("그 외") → 합계 100% 유지
    if (nrow(cd) > 8) {
      top7 <- cd[1:7, ]
      rest <- cd[8:nrow(cd), ]
      cd <- bind_rows(
        top7,
        data.frame(카테고리 = paste0("그 외 ", nrow(rest), "개"),
                   금액 = sum(rest$금액),
                   비중 = round(sum(rest$비중), 1),
                   stringsAsFactors = FALSE)
      )
    }
    mx <- max(cd$비중, 1)
    lapply(seq_len(nrow(cd)), function(i) {
      r <- cd[i, ]
      w <- min(100, max(0, r$비중 / mx * 100))   # 가장 큰 항목 기준 상대 길이
      div(class = "item-bar-row",
          div(class = "item-name", r$카테고리),
          div(class = "item-track", title = paste0(comma(r$금액), "원"),
              div(class = "item-fill", style = paste0("width:", w, "%;"))),
          div(class = "item-pct", paste0(format(round(r$비중, 1), nsmall = 1), "%"))
      )
    })
  })
  
  output$plot_peer_bar <- renderPlot({
    st <- stats()
    df_p <- st$detail_tbl %>%
      select(비교항목, 내비중, 유형평균비중) %>%
      pivot_longer(-비교항목, names_to = "구분", values_to = "비중") %>%
      mutate(비교항목 = factor(비교항목, levels = rev(st$detail_tbl$비교항목)))
    
    ggplot(df_p, aes(x = 비교항목, y = 비중, fill = 구분)) +
      geom_col(position = position_dodge(width = 0.72), width = 0.55) +
      geom_text(aes(label = paste0(비중, "%")),
                position = position_dodge(width = 0.72),
                hjust = -0.1, size = 3.3, fontface = "bold") +
      coord_flip() +
      scale_y_continuous(limits = c(0, max(df_p$비중, 50) * 1.18), labels = function(x) paste0(x, "%")) +
      scale_fill_manual(
        values = c("내비중" = "#288D5B", "유형평균비중" = "#3B82F6"),
        labels = c("내비중" = "내 지출", "유형평균비중" = paste0(input$student_type, " 평균"))
      ) +
      theme_minimal(base_size = 12, base_family = plot_font) +
      theme(
        legend.position = "none",
        panel.grid.major.y = element_blank(),
        axis.title = element_blank()
      )
  })
  
  output$ui_dow_bars <- renderUI({
    st <- stats()
    mx <- max(st$dow_tbl$일평균지출, na.rm = TRUE)
    if (is.na(mx) || mx <= 0) mx <- 1
    lapply(seq_len(nrow(st$dow_tbl)), function(i) {
      r <- st$dow_tbl[i, ]
      w <- round(r$일평균지출 / mx * 100, 0)
      div(class = "dow-row",
          div(class = "dow-name", as.character(r$요일)),
          div(class = "dow-track", div(class = "dow-fill", style = paste0("width:", w, "%;"))),
          div(class = "dow-val", paste0(comma(r$일평균지출), "원"))
      )
    })
  })
  
  output$ui_school_split <- renderUI({
    st <- stats()
    on_row  <- st$school_tbl[st$school_tbl$구분 == "등교일", ]
    off_row <- st$school_tbl[st$school_tbl$구분 == "비등교일", ]
    div(class = "school-split-box",
        div(class = "split-col",
            span(style = "font-size:20px;", "🏫"),
            div(
              div(style = "font-size:12px; color:#64748B;", paste0("등교일 ", on_row$일수, "일")),
              div(style = "font-size:14.5px; font-weight:800;", paste0("일평균 ", comma(on_row$일평균), "원"))
            )
        ),
        div(class = "split-col",
            span(style = "font-size:20px;", "🏠"),
            div(
              div(style = "font-size:12px; color:#64748B;", paste0("비등교일 ", off_row$일수, "일")),
              div(style = "font-size:14.5px; font-weight:800;", paste0("일평균 ", comma(off_row$일평균), "원"))
            )
        )
    )
  })
  
  output$plot_income_donut <- renderPlot({
    st <- stats()
    # 총수입 안에서 소비·저축·잔액이 차지하는 비중을 한눈에 표시
    rem <- max(0, rv$income - st$net_spend - rv$saving)
    d_df <- data.frame(
      구분 = c("소비", "저축", "잔액"),
      금액 = c(max(0, st$net_spend), max(0, rv$saving), rem)
    ) %>%
      mutate(비중 = if (sum(금액) > 0) 금액 / sum(금액) * 100 else 0,
             표시 = ifelse(금액 > 0, paste0(round(비중, 1), "%"), ""))
    ggplot(d_df, aes(x = 2, y = 금액, fill = 구분)) +
      geom_col(width = 0.72, color = "white", linewidth = 1) +
      coord_polar(theta = "y") +
      xlim(0.55, 2.45) +
      scale_fill_manual(values = c("소비" = "#288D5B", "저축" = "#75C9A0", "잔액" = "#E2E8F0")) +
      geom_text(aes(label = 표시), position = position_stack(vjust = 0.5),
                size = 3.2, color = "#17324D", fontface = "bold", na.rm = TRUE) +
      annotate("text", x = 0.55, y = 0, label = "수입
구성", size = 3.6,
               lineheight = 0.95, fontface = "bold", color = "#334155") +
      theme_void(base_family = plot_font) +
      theme(legend.position = "right", legend.title = element_blank(),
            legend.text = element_text(size = 9, face = "bold"),
            plot.margin = margin(0, 0, 0, 0))
  })
  
  output$plot_forecast_line <- renderPlot({
    st <- stats()
    ggplot(st$daily_cum, aes(x = 날짜, y = 누적지출)) +
      geom_line(color = "#1E293B", linewidth = 1.1) +
      geom_hline(yintercept = rv$peer_avg_monthly, linetype = "dashed", color = "#3B82F6") +
      scale_y_continuous(labels = function(x) paste0(round(x / 10000), "만")) +
      theme_minimal(base_size = 11, base_family = plot_font) +
      labs(x = NULL, y = NULL)
  })
  
  observeEvent(input$an_sel_click, {
    rv$an_sel <- if (identical(rv$an_sel, input$an_sel_click)) "" else input$an_sel_click
  })
  
  output$ui_analysis_report <- renderUI({
    st <- stats()
    d <- st$detail_tbl %>% arrange(desc(평균대비차액))
    over_n <- sum(d$평균대비차액 > 0)
    worst <- d[1, ]
    best <- d[nrow(d), ]
    mx <- max(c(d$유형평균지출, d$내지출액, 1))
    diff_total <- st$peer_diff_amt
    
    kpi <- function(lbl, val, sub, cls = "") div(class = paste("an-kpi", cls), div(class = "lbl", lbl), div(class = "val", val), div(class = "sub", sub))
    kpis <- div(class = "an-kpis",
      kpi("전체 평균 대비", paste0(ifelse(diff_total >= 0, "+", "−"), comma(abs(diff_total)), "원"),
          paste0("평균보다 ", abs(st$peer_diff_pct), "% ", ifelse(diff_total >= 0, "많이 씀", "적게 씀")), if (diff_total > 0) "bad" else "good"),
      kpi("평균 초과 항목", paste0(over_n, "개 / ", nrow(d), "개"), "초과한 비교 항목 수", if (over_n > 0) "bad" else "good"),
      kpi("가장 많이 초과", if (worst$평균대비차액 > 0) worst$비교항목 else "없음",
          if (worst$평균대비차액 > 0) paste0("+", comma(worst$평균대비차액), "원") else "모든 항목이 평균 이내", if (worst$평균대비차액 > 0) "bad" else "good"),
      kpi("소득 대비 소비", paste0(st$spend_income_ratio, "%"), paste0("또래 ", st$peer_grade, "등급 · 소득 ", st$income_grade, "등급"))
    )
    
    # 항목을 클릭하면 해당 항목에 속한 지출 내역을 펼쳐서 보여줌
    detail_for <- function(name, my_amt) {
      tx <- st$tx_df
      cats <- st$map_list[[name]]
      mapped_all <- unlist(st$map_list)
      sub <- if (name == "기타·공과금") tx[tx$카테고리 %in% cats | !(tx$카테고리 %in% mapped_all), , drop = FALSE]
             else tx[tx$카테고리 %in% cats, , drop = FALSE]
      sub <- sub[order(-sub$순금액), , drop = FALSE]
      has_rent <- name == "기타·공과금" && st$rent_included > 0
      
      by_cat <- if (nrow(sub) > 0) aggregate(순금액 ~ 카테고리, data = sub, FUN = sum) else data.frame(카테고리 = character(), 순금액 = numeric())
      by_cat <- by_cat[order(-by_cat$순금액), , drop = FALSE]
      chips <- lapply(seq_len(nrow(by_cat)), function(k) span(paste0(by_cat$카테고리[k], " ", comma(by_cat$순금액[k]), "원")))
      if (has_rent) chips <- c(list(span(paste0("월세 ", comma(st$rent_included), "원"))), chips)
      
      tx_rows <- lapply(seq_len(nrow(sub)), function(k) {
        x <- sub[k, ]
        is_ref <- !is.na(x$유형) && x$유형 == "환불"
        tags$tr(
          tags$td(format(as.Date(x$날짜), "%m/%d")),
          tags$td(x$가맹점),
          tags$td(x$카테고리),
          tags$td(class = if (is_ref) "refund" else NULL, paste0(if (is_ref) "환불 " else "", comma(x$순금액), "원"))
        )
      })
      if (has_rent) tx_rows <- c(list(tags$tr(tags$td("매월"), tags$td("월세"), tags$td("월세"), tags$td(paste0(comma(st$rent_included), "원")))), tx_rows)
      
      div(class = "an-detail",
          div(class = "an-detail-head",
              span(class = "ttl", paste0(name, " 지출 내역")),
              span(class = "sum", paste0(length(tx_rows), "건 · 합계 ", comma(my_amt), "원"))),
          if (length(chips) > 0) div(class = "an-detail-chips", chips),
          if (length(tx_rows) == 0) div(style = "color:#64748B; font-size:13px; padding:6px 2px;", "이 항목에 해당하는 지출이 없어요.")
          else div(class = "an-tx-wrap",
                   tags$table(class = "an-tx",
                              tags$thead(tags$tr(tags$th("날짜"), tags$th("가맹점"), tags$th("카테고리"), tags$th("금액"))),
                              tags$tbody(tx_rows))))
    }
    
    rows <- lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      cls <- if (r$평균대비차액 > 0) "over" else if (r$평균대비차액 < -3000) "save" else "even"
      badge <- if (cls == "over") paste0("▲ +", comma(r$평균대비차액), "원 초과")
               else if (cls == "save") paste0("▼ ", comma(abs(r$평균대비차액)), "원 절약")
               else "● 평균 수준"
      is_open <- identical(rv$an_sel, r$비교항목)
      row_ui <- div(class = paste("an-row clickable", if (cls != "even") cls else "", if (is_open) "open" else ""),
          onclick = sprintf("Shiny.setInputValue('an_sel_click', '%s', {priority: 'event'});", r$비교항목),
          title = "클릭하면 이 항목의 지출 내역을 볼 수 있어요",
          div(div(class = "an-name", r$비교항목, span(class = "an-caret", if (is_open) "▲" else "▼")),
              div(class = "an-sub", paste0("내 비중 ", r$내비중, "% · 평균 ", r$유형평균비중, "%"))),
          div(
            div(class = "an-bar-line", span(class = "who", "내"),
                div(class = "an-track", div(class = paste("an-fill mine", if (cls == "over") "over" else ""), style = paste0("width:", round(r$내지출액 / mx * 100), "%;"))),
                span(class = "amt", paste0(comma(r$내지출액), "원"))),
            div(class = "an-bar-line", span(class = "who", "평균"),
                div(class = "an-track", div(class = "an-fill peer", style = paste0("width:", round(r$유형평균지출 / mx * 100), "%;"))),
                span(class = "amt", paste0(comma(r$유형평균지출), "원")))
          ),
          div(class = paste("an-badge", cls), badge))
      if (is_open) tagList(row_ui, detail_for(r$비교항목, r$내지출액)) else row_ui
    })
    
    tagList(
      kpis,
      div(class = "an-legend", span(style = "color:#288D5B;", "■ 내 지출"), span(style = "color:#3B82F6;", paste0("■ ", input$student_type, " 평균")), span("(많이 초과한 항목 순 · 항목을 클릭하면 지출 내역이 펼쳐져요)")),
      rows
    )
  })
  
  output$tbl_detail_report <- renderDT({
    st <- stats()
    out <- st$detail_tbl %>%
      mutate(
        유형평균지출 = paste0(comma(유형평균지출), "원"),
        내지출액 = paste0(comma(내지출액), "원"),
        평균대비차액 = paste0(ifelse(평균대비차액 >= 0, "+", ""), comma(평균대비차액), "원"),
        유형평균비중 = paste0(유형평균비중, "%"),
        내비중 = paste0(내비중, "%"),
        소득대비비중 = paste0(소득대비비중, "%")
      ) %>%
      select(비교항목, 유형평균지출, 내지출액, 평균대비차액, 유형평균비중, 내비중, 소득대비비중, 진단)
    datatable(out, rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  
  output$ui_pattern_detail_tbl <- renderUI({
    st <- stats()
    v1 <- function(x) if (length(x) == 0 || is.na(x[1])) 0 else x[1]
    on_avg  <- v1(st$school_tbl$일평균[st$school_tbl$구분 == "등교일"])
    off_avg <- v1(st$school_tbl$일평균[st$school_tbl$구분 == "비등교일"])
    top_name <- as.character(st$top_dow$요일)
    mx <- max(st$dow_tbl$일평균지출, 1)
    
    chip <- function(lbl, val, sub) div(class = "an-kpi", div(class = "lbl", lbl), div(class = "val", val), div(class = "sub", sub))
    chips <- div(class = "pt-chips",
      chip("가장 많이 쓰는 요일", paste0(top_name, "요일"), paste0("일평균 ", comma(st$top_dow$일평균지출), "원")),
      chip("🏫 등교일 일평균", paste0(comma(on_avg), "원"), "정기·추가 등교일 기준"),
      chip("🏠 비등교일 일평균", paste0(comma(off_avg), "원"), if (on_avg > off_avg) "등교일보다 적게 씀" else "등교일보다 많이 씀")
    )
    
    rows <- lapply(seq_len(nrow(st$dow_tbl)), function(i) {
      r <- st$dow_tbl[i, ]
      is_top <- as.character(r$요일) == top_name
      tags$tr(class = if (is_top) "top-day" else NULL,
        tags$td(paste0(as.character(r$요일), "요일", if (is_top) " 🔺" else "")),
        tags$td(span(class = paste("pt-badge", if (r$구분 == "등교일") "on" else "off"), r$구분), span(style = "color:#94A3B8; font-size:11.5px; margin-left:6px;", paste0(r$일수, "일"))),
        tags$td(paste0(r$결제건수, "건")),
        tags$td(paste0(comma(r$총지출), "원")),
        tags$td(paste0(comma(r$식비지출), "원")),
        tags$td(paste0(comma(r$여가지출), "원")),
        tags$td(span(class = "pt-bar", style = paste0("width:", round(r$일평균지출 / mx * 70), "px;")), strong(paste0(comma(r$일평균지출), "원")))
      )
    })
    tagList(
      chips,
      tags$table(class = "pattern-tbl",
                 tags$thead(tags$tr(
                   tags$th("요일"), tags$th("구분"), tags$th("결제"),
                   tags$th("총 지출"), tags$th("식비"), tags$th("카페·문화"), tags$th("일평균 지출")
                 )),
                 tags$tbody(rows)
      )
    )
  })
  
  output$ui_coach_comments <- renderUI({
    st <- stats()
    over <- st$over_items %>% arrange(desc(평균대비차액))
    top_d <- st$top_dow
    v1 <- function(x) if (length(x) == 0 || is.na(x[1])) 0 else x[1]
    on_avg  <- v1(st$school_tbl$일평균[st$school_tbl$구분 == "등교일"])
    off_avg <- v1(st$school_tbl$일평균[st$school_tbl$구분 == "비등교일"])
    
    card <- function(ico, title, head, body, warn = FALSE) {
      div(class = if (warn) "cm-card warn" else "cm-card",
          div(class = "cm-ico", ico),
          div(div(class = "cm-title", title), div(class = "cm-head", head), div(class = "cm-body", body)))
    }
    
    c1 <- if (nrow(over) > 0) {
      item_tags <- lapply(seq_len(nrow(over)), function(i)
        tagList(tags$strong(over$비교항목[i]), paste0(" (+", comma(over$평균대비차액[i]), "원)"), if (i < nrow(over)) ", "))
      card("🚨", "1. 우선 줄이면 좋은 항목",
           paste0("평균 초과 ", nrow(over), "개 항목 · 합계 +", comma(sum(over$평균대비차액)), "원"),
           tagList(paste0(input$student_type, " 평균보다 많이 쓴 항목: "), item_tags,
                   paste0(". 초과액의 절반(약 ", comma(round(sum(over$평균대비차액) * 0.5, 0)), "원)만 줄여도 저축 여력이 크게 늘어요.")),
           warn = TRUE)
    } else {
      card("✅", "1. 우선 줄이면 좋은 항목", "모든 항목이 평균 이내예요",
           paste0("주요 항목이 ", input$student_type, " 평균 안에서 관리되고 있어요. 지금처럼 유지하면서 저축 비중을 조금씩 높여 보세요."))
    }
    
    c2 <- card("📅", "2. 요일·등교일 소비 패턴",
               paste0(as.character(top_d$요일), "요일 일평균 ", comma(top_d$일평균지출), "원으로 가장 높아요"),
               paste0("등교일 일평균은 ", comma(on_avg), "원, 비등교일은 ", comma(off_avg), "원이에요. ",
                      if (on_avg > off_avg) "등교일 식사·카페 결제를 주 1~2회만 줄여도 월간 지출을 낮출 수 있어요."
                      else "비등교일(주말) 지출이 더 높으니 주말 약속·쇼핑 예산을 따로 정해 보세요."))
    
    c3 <- card("⚖️", paste0("3. 총수입(", comma(rv$income), "원) 대비 소비·저축"),
               paste0("소비율 ", st$spend_income_ratio, "% · 저축률 ", st$saving_income_ratio, "%"),
               tagList("또래 유형 등급 ", tags$strong(paste0(st$peer_grade, "등급")), ", 소득 대비 소비 등급 ",
                       tags$strong(paste0(st$income_grade, "등급")), "으로 나타났어요."))
    
    tagList(c1, c2, c3)
  })
  
  output$tbl_history <- renderDT({
    datatable(rv$data, rownames = FALSE, options = list(pageLength = 15))
  })
}

shinyApp(ui = ui, server = server)