## ============================================================
## Kuresel Sistem Projesi - Shiny Dashboard
## ============================================================
## Calistirma:
##   shiny::runApp(".", launch.browser = TRUE)
##
## Gerekli veri dosyalari (data/ klasoru icinde):
##   global_veri_analiz.csv
##   global_veri_zaman_serisi.csv
##   coropleth_data.rds
##   admin1_data.rds
##
## Kurulum (ilk sefer): bu betik gerekli paketleri otomatik yukler.
## ============================================================

## ------------------------------------------------------------
## OTOMATIK CALISMA DIZINI: app.R'in oldugu klasore gec.
## RStudio'da "Run App" ve shiny::runApp() bunu otomatik yapar;
## source() veya farkli yollar icin yedek mekanizma.
## ------------------------------------------------------------
.tespit_proje_dizini <- function() {
  ## 1) RStudio'da source() veya acik olan dosyadan
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    yol <- tryCatch(rstudioapi::getActiveDocumentContext()$path,
                    error = function(e) "")
    if (nzchar(yol)) return(dirname(yol))
  }
  ## 2) Rscript --file= argumanindan
  args <- commandArgs(trailingOnly = FALSE)
  ip <- grep("^--file=", args, value = TRUE)
  if (length(ip) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", ip[1]))))
  }
  ## 3) Mevcut calisma dizini data/ iceriyorsa
  if (file.exists("data/global_veri_analiz.csv")) return(getwd())
  NULL
}
.proje_dizini <- .tespit_proje_dizini()
if (!is.null(.proje_dizini) && getwd() != .proje_dizini) {
  setwd(.proje_dizini)
}

ihtiyac <- c(
  "shiny",
  "bslib",            ## modern Bootstrap 5 UI
  "bsicons",          ## bs_icon ikonlari
  "shinyWidgets",     ## pickerInput vs.
  "leaflet", "leaflet.extras",
  "DT", "plotly", "ggplot2",
  "dplyr", "tidyr", "scales",
  "corrplot",
  "sf",               ## coropleth icin
  "rnaturalearth"     ## Rusya geometry yenileme icin
)
yeni <- ihtiyac[!(ihtiyac %in% installed.packages()[, "Package"])]
if (length(yeni) > 0) install.packages(yeni, repos = "https://cloud.r-project.org")
invisible(lapply(ihtiyac, library, character.only = TRUE))

## ============================================================
## VERI YUKLE
## ============================================================
veri  <- read.csv("data/global_veri_analiz.csv",
                  fileEncoding = "UTF-8", stringsAsFactors = FALSE)
zaman <- read.csv("data/global_veri_zaman_serisi.csv",
                  fileEncoding = "UTF-8", stringsAsFactors = FALSE)

veri$Risk_Yeni    <- factor(veri$Risk_Yeni,
                            levels = c("Dusuk", "Orta", "Yuksek", "Kritik"))
veri$Analiz_Grubu <- as.factor(veri$Analiz_Grubu)

## Coropleth poligonlari
coropleth_data <- if (file.exists("data/coropleth_data.rds")) {
  readRDS("data/coropleth_data.rds")
} else {
  NULL
}

## ----------------------------------------------------------------
## Antimeridian fix: Rusya geometrisini Natural Earth'ten taze al
## ----------------------------------------------------------------
## Script 05'in Pacific-shift mantigi Rusya'da garip artifaktlar
## birakiyor (rendering Avrupa/Atlantik'e kayiyor; wrap_dateline
## kesim siyah cizgi olusturuyor).
## Cozum: NE'nin orijinal Rusya MULTIPOLYGON'u Chukotka'yi ayri
## sub-polygon olarak zaten tutar (kesim gerekmez). Sadece geometry'yi
## degistir, metrik sutunlarina dokunma.
if (!is.null(coropleth_data)) {
  sorunlu_iso <- c("RUS", "USA", "FJI", "NZL", "KIR")

  ## ADIM 1 (opsiyonel): rnaturalearth kuruluysa orijinal poligonlari kullan
  if (requireNamespace("rnaturalearth", quietly = TRUE)) {
    world_fresh <- tryCatch(
      rnaturalearth::ne_countries(scale = "medium", returnclass = "sf"),
      error = function(e) NULL
    )
    if (!is.null(world_fresh)) {
      for (iso in sorunlu_iso) {
        idx_eski <- which(coropleth_data$iso_a3 == iso)
        idx_yeni <- which(world_fresh$adm0_a3 == iso)
        if (length(idx_eski) > 0 && length(idx_yeni) > 0) {
          sf::st_geometry(coropleth_data)[idx_eski] <-
            sf::st_geometry(world_fresh)[idx_yeni[1]]
        }
      }
    }
  }

  ## ADIM 2 (ZORUNLU): st_wrap_dateline ile 180 meridyenini temizle.
  ## Bu sf'in built-in fonksiyonu, hicbir ekstra pakete bagimli degil.
  ## Sola kayik cizgi artifactini engeller; sf yuklendigi surece calisir.
  for (iso in sorunlu_iso) {
    idx <- which(coropleth_data$iso_a3 == iso)
    if (length(idx) > 0) {
      g_wrapped <- tryCatch(
        sf::st_wrap_dateline(
          sf::st_geometry(coropleth_data)[idx],
          options = c("WRAPDATELINE=YES", "DATELINEOFFSET=180"),
          quiet = TRUE
        ),
        error = function(e) NULL
      )
      if (!is.null(g_wrapped)) {
        sf::st_geometry(coropleth_data)[idx] <- g_wrapped
      }
    }
  }
  cat("Dateline fix: ", length(sorunlu_iso),
      " ulke icin antimeridian wrap uygulandi.\n", sep = "")
}

## Admin1 (il/eyalet) gercek idari sinirlar
admin1_data <- if (file.exists("data/admin1_data.rds")) {
  readRDS("data/admin1_data.rds")
} else {
  NULL
}

## Renk paletleri
RISK_RENK <- c(Dusuk = "#27ae60", Orta = "#3498db",
               Yuksek = "#f39c12", Kritik = "#e74c3c")

## Ulke (Turkce) -> Kita haritasi: ana harita tooltip/detay'inda gosterilir.
## coropleth_data'da continent yok, bu yuzden veri'den ureken anlik look-up.
ULKE_KITA_MAP <- if (exists("veri") && "Ulke" %in% names(veri) && "Kita" %in% names(veri)) {
  setNames(as.character(veri$Kita), as.character(veri$Ulke))
} else character(0)
ULKE_KITA_MAP <- ULKE_KITA_MAP[!duplicated(names(ULKE_KITA_MAP))]


## ============================================================
## UI - Modern bslib (Bootstrap 5) tasarim
## ============================================================

ui <- page_navbar(
  title = tags$span(
    style = "display:inline-flex;align-items:center;gap:10px;",
    tags$span(style = "font-size:22px;", HTML("&#127758;")),
    tags$span(style = "font-weight:800;letter-spacing:-0.3px;font-size:17px;",
              "Kuresel Sistem")
  ),
  window_title = "Kuresel Sistem Projesi",
  id = "menu",
  fillable = TRUE,
  collapsible = TRUE,

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary       = "#10b981",
    secondary     = "#059669",
    success       = "#10b981",
    info          = "#06b6d4",
    warning       = "#f59e0b",
    danger        = "#ef4444",
    base_font     = font_google("Plus Jakarta Sans"),
    heading_font  = font_google("Outfit"),
    code_font     = font_google("JetBrains Mono"),
    "navbar-bg"             = "#064e3b",
    "body-bg"               = "#f8fafc",
    "card-border-radius"    = "14px",
    "card-cap-bg"           = "transparent",
    "card-box-shadow"       = "0 1px 3px rgba(0,0,0,0.04), 0 4px 20px rgba(0,0,0,0.04)"
  ),

  header = tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;500;600;700;800&family=Outfit:wght@500;600;700;800;900&family=DM+Sans:wght@400;500;600;700&display=swap"),
    tags$style(HTML("
      /* === GLOBAL TIPOGRAFI === */
      body { -webkit-font-smoothing: antialiased; font-feature-settings: 'ss01','cv11'; }
      h1,h2,h3,h4,h5,h6,.h1,.h2,.h3,.h4,.h5,.h6 {
        font-family: 'Outfit', 'Plus Jakarta Sans', sans-serif;
        letter-spacing: -0.02em; font-weight: 700;
      }

      /* === NAVBAR MODERN GORUNUM === */
      .navbar {
        background: linear-gradient(135deg, #022c22 0%, #064e3b 55%, #065f46 100%) !important;
        box-shadow: 0 2px 12px rgba(6,78,59,0.25);
        padding: 10px 20px;
        border-bottom: 1px solid rgba(16,185,129,0.18);
      }
      .navbar-brand { font-size: 17px !important; display: flex; align-items: center; }
      .navbar .nav-link {
        color: rgba(255,255,255,0.78) !important; font-weight: 500;
        font-size: 14px; transition: all 0.2s; border-radius: 8px;
        margin: 0 2px; padding: 8px 14px;
      }
      .navbar .nav-link:hover { color: #fff !important; background: rgba(255,255,255,0.08); }
      .navbar .nav-link.active {
        color: #fff !important;
        background: rgba(16,185,129,0.28) !important;
        box-shadow: 0 2px 6px rgba(16,185,129,0.3);
      }

      /* === KARTLAR === */
      .card, .bslib-card {
        border: none !important; border-radius: 14px !important;
        background: #ffffff;
        transition: transform 0.15s ease, box-shadow 0.2s ease;
      }
      .card:hover { box-shadow: 0 4px 16px rgba(0,0,0,0.06), 0 12px 32px rgba(0,0,0,0.06) !important; }
      .card-header {
        background: transparent !important;
        border-bottom: 1px solid #f1f5f9 !important;
        font-weight: 700; font-size: 13px; letter-spacing: 0.02em;
        color: #334155; padding: 14px 18px; text-transform: uppercase;
        font-family: 'Outfit', 'Plus Jakarta Sans', sans-serif;
      }
      .card-body { padding: 18px; }

      /* === SIDEBAR === */
      .bslib-sidebar-layout > .sidebar {
        background: linear-gradient(180deg, #ffffff 0%, #f8fafc 100%) !important;
        border-right: 1px solid #e2e8f0 !important;
      }

      /* === FORM ELEMANLARI === */
      .form-control, .selectize-input, .selectize-dropdown {
        border-radius: 10px !important;
        border: 1.5px solid #e2e8f0 !important;
        transition: all 0.15s; font-size: 13px;
      }
      .form-control:focus, .selectize-input.focus {
        border-color: #10b981 !important;
        box-shadow: 0 0 0 3px rgba(16,185,129,0.15) !important;
      }
      .form-check-input:checked {
        background-color: #10b981 !important; border-color: #10b981 !important;
      }
      .form-check-input:focus {
        box-shadow: 0 0 0 3px rgba(16,185,129,0.2) !important;
      }
      .btn-primary {
        background: linear-gradient(135deg,#10b981,#059669) !important;
        border: none !important; border-radius: 10px !important;
        font-weight: 600;
      }

      /* === METRIK INTRO BANNER === */
      .metrik-intro {
        display: flex;
        align-items: center;
        gap: 10px;
        padding: 10px 12px;
        margin-bottom: 12px;
        background: linear-gradient(135deg, #ecfdf5 0%, #f0fdf4 100%);
        border: 1px solid #d1fae5;
        border-radius: 10px;
        box-shadow: 0 1px 2px rgba(16,185,129,0.06);
      }
      .metrik-intro-icon {
        flex-shrink: 0;
        width: 32px; height: 32px;
        display: flex; align-items: center; justify-content: center;
        background: linear-gradient(135deg, #10b981, #059669);
        color: #fff;
        border-radius: 8px;
        font-size: 16px;
        box-shadow: 0 2px 6px rgba(16,185,129,0.25);
      }
      .metrik-intro-baslik {
        font-weight: 700; font-size: 12px;
        color: #047857;
        text-transform: uppercase; letter-spacing: 0.04em;
      }
      .metrik-intro-alt {
        font-size: 11px; color: #64748b;
        line-height: 1.35; margin-top: 1px;
      }

      /* === RADIO METRIK SECICI - KART BUTON STILI === */
      /* Default radio circle'i sakla — ama tiklanabilir bırak (event hatasiz) */
      .metrik-secici input[type='radio'],
      .metrik-secici .form-check-input,
      .metrik-secici .shiny-options-group input {
        position: absolute !important;
        left: 8px !important;
        top: 12px !important;
        opacity: 0 !important;
        width: 18px !important;
        height: 18px !important;
        margin: 0 !important;
        z-index: 2;
      }

      /* Her secenek = tikllanabilir kart */
      .metrik-secici .form-check,
      .metrik-secici .radio,
      .metrik-secici .shiny-options-group > div {
        display: block !important;
        position: relative !important;
        margin: 0 0 8px 0 !important;
        padding: 11px 40px 11px 14px !important;
        background: #ffffff !important;
        border: 1.5px solid #e2e8f0 !important;
        border-left-width: 4px !important;
        border-radius: 12px !important;
        cursor: pointer !important;
        transition: all 0.2s ease !important;
        box-shadow: 0 1px 2px rgba(15,23,42,0.04);
      }

      /* Label tum kart yuzeyini kaplar */
      .metrik-secici label,
      .metrik-secici .form-check-label {
        display: block !important;
        width: 100% !important;
        margin: 0 !important;
        padding: 0 !important;
        cursor: pointer !important;
        font-weight: 600 !important;
        font-size: 13px !important;
        color: #1e293b !important;
        line-height: 1.3 !important;
      }

      /* Kategori ikon */
      .metrik-cat {
        display: inline-flex !important;
        align-items: center; justify-content: center;
        width: 22px; height: 22px;
        margin-right: 7px;
        font-size: 13px;
        vertical-align: middle;
        border-radius: 6px;
      }
      .cat-risk  { color: #ef4444; background: #fef2f2; }
      .cat-hdi   { color: #a855f7; background: #fae8ff; }
      .cat-env   { color: #10b981; background: #ecfdf5; }
      .cat-demo  { color: #f59e0b; background: #fffbeb; }
      .cat-tech  { color: #06b6d4; background: #ecfeff; }

      .metrik-baslik {
        font-weight: 700 !important;
        font-size: 13px !important;
        color: #1e293b !important;
        vertical-align: middle;
      }

      /* Kategori rozeti */
      .metrik-rozet {
        display: inline-block;
        margin-left: 6px;
        padding: 1px 7px;
        font-size: 9px; font-weight: 800;
        letter-spacing: 0.06em;
        border-radius: 999px;
        vertical-align: middle;
      }
      .rozet-risk { background: #fef2f2; color: #b91c1c; }
      .rozet-hdi  { background: #fae8ff; color: #7e22ce; }
      .rozet-env  { background: #ecfdf5; color: #047857; }
      .rozet-demo { background: #fffbeb; color: #b45309; }
      .rozet-tech { background: #ecfeff; color: #0e7490; }

      /* Aciklama satiri */
      .metrik-aciklama {
        font-size: 11px !important;
        color: #64748b !important;
        font-weight: 400 !important;
        margin-top: 5px !important;
        line-height: 1.4 !important;
        padding-left: 29px;
      }

      /* Kategoriye gore sol border rengi (CSS :has) */
      .metrik-secici .form-check:has(.cat-risk) { border-left-color: #ef4444 !important; }
      .metrik-secici .form-check:has(.cat-hdi)  { border-left-color: #a855f7 !important; }
      .metrik-secici .form-check:has(.cat-env)  { border-left-color: #10b981 !important; }
      .metrik-secici .form-check:has(.cat-demo) { border-left-color: #f59e0b !important; }
      .metrik-secici .form-check:has(.cat-tech) { border-left-color: #06b6d4 !important; }
      .metrik-secici .radio:has(.cat-risk),
      .metrik-secici .shiny-options-group > div:has(.cat-risk) { border-left-color: #ef4444 !important; }
      .metrik-secici .radio:has(.cat-hdi),
      .metrik-secici .shiny-options-group > div:has(.cat-hdi)  { border-left-color: #a855f7 !important; }
      .metrik-secici .radio:has(.cat-env),
      .metrik-secici .shiny-options-group > div:has(.cat-env)  { border-left-color: #10b981 !important; }
      .metrik-secici .radio:has(.cat-demo),
      .metrik-secici .shiny-options-group > div:has(.cat-demo) { border-left-color: #f59e0b !important; }
      .metrik-secici .radio:has(.cat-tech),
      .metrik-secici .shiny-options-group > div:has(.cat-tech) { border-left-color: #06b6d4 !important; }

      /* HOVER */
      .metrik-secici .form-check:hover,
      .metrik-secici .radio:hover,
      .metrik-secici .shiny-options-group > div:hover {
        border-color: #6ee7b7 !important;
        background: #fafbff !important;
        transform: translateY(-1px);
        box-shadow: 0 4px 12px rgba(16,185,129,0.10);
      }
      .metrik-secici .form-check:hover .metrik-aciklama,
      .metrik-secici .radio:hover .metrik-aciklama { color: #475569 !important; }

      /* SECILI: :has() ile (modern tarayicilar) */
      .metrik-secici .form-check:has(input:checked),
      .metrik-secici .radio:has(input:checked),
      .metrik-secici .shiny-options-group > div:has(input:checked) {
        border-color: #10b981 !important;
        background: linear-gradient(135deg, #ecfdf5 0%, #f0fdf4 100%) !important;
        box-shadow: 0 6px 16px rgba(16,185,129,0.18) !important;
        transform: translateY(-1px);
      }
      .metrik-secici .form-check:has(input:checked) label,
      .metrik-secici .radio:has(input:checked) label,
      .metrik-secici .shiny-options-group > div:has(input:checked) label {
        color: #047857 !important;
      }

      /* Sag tarafa secili rozeti (checkmark) */
      .metrik-secici .form-check:has(input:checked)::after,
      .metrik-secici .radio:has(input:checked)::after,
      .metrik-secici .shiny-options-group > div:has(input:checked)::after {
        content: '\\2713';
        position: absolute;
        right: 12px; top: 50%;
        transform: translateY(-50%);
        width: 24px; height: 24px;
        background: linear-gradient(135deg, #10b981, #059669);
        color: #fff;
        border-radius: 50%;
        display: flex;
        align-items: center;
        justify-content: center;
        font-size: 13px; font-weight: 800;
        box-shadow: 0 2px 8px rgba(16,185,129,0.4);
        animation: pop 0.25s ease-out;
      }
      @keyframes pop {
        0%   { transform: translateY(-50%) scale(0.4); opacity: 0; }
        70%  { transform: translateY(-50%) scale(1.15); opacity: 1; }
        100% { transform: translateY(-50%) scale(1); }
      }

      /* === DT TABLO === */
      table.dataTable thead th {
        background: #f8fafc !important; color: #334155 !important;
        font-weight: 700 !important; font-size: 12px;
        text-transform: uppercase; letter-spacing: 0.04em;
        border-bottom: 2px solid #e2e8f0 !important;
      }
      table.dataTable tbody tr:hover { background: #f8fafc !important; }

      /* === LEAFLET === */
      .leaflet-container {
        border-radius: 12px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.06);
      }
      .leaflet-control-layers, .leaflet-bar {
        border-radius: 8px !important; border: none !important;
        box-shadow: 0 2px 8px rgba(0,0,0,0.12) !important;
      }
      /* Ulke etiket tile'i icin custom pane: polygon'larin (overlayPane
         z=400) gorsel olarak ustunde, ama pointer-events:none ile click
         ve hover'in poligona ulasmasina izin verir. */
      .leaflet-ulkeetiket-pane,
      .leaflet-ulkeetiket-pane * {
        pointer-events: none !important;
      }

      /* === SCROLLBAR === */
      ::-webkit-scrollbar { width: 10px; height: 10px; }
      ::-webkit-scrollbar-track { background: #f1f5f9; }
      ::-webkit-scrollbar-thumb { background: #cbd5e1; border-radius: 10px; border: 2px solid #f1f5f9; }
      ::-webkit-scrollbar-thumb:hover { background: #94a3b8; }

      /* === GIRIS ANIMASYONU === */
      .card { animation: fadeInUp 0.4s ease-out both; }
      @keyframes fadeInUp {
        from { opacity: 0; transform: translateY(8px); }
        to   { opacity: 1; transform: translateY(0); }
      }

      /* === HARITA TOOLTIP MODERN KART === */
      .leaflet-tooltip.ulke-tooltip-wrap {
        background: linear-gradient(135deg, rgba(15,23,42,0.96) 0%, rgba(30,41,59,0.96) 100%) !important;
        color: #ffffff !important;
        border: 1px solid rgba(255,255,255,0.10) !important;
        border-radius: 12px !important;
        padding: 12px 16px !important;
        box-shadow: 0 10px 28px rgba(0,0,0,0.35), 0 2px 6px rgba(0,0,0,0.15) !important;
        font-family: 'Plus Jakarta Sans', sans-serif !important;
        min-width: 200px;
        white-space: normal;
        backdrop-filter: blur(6px); -webkit-backdrop-filter: blur(6px);
        pointer-events: none;
      }
      .leaflet-tooltip.ulke-tooltip-wrap:before { display: none !important; }
      .ulke-tooltip-baslik {
        font-size: 14px; font-weight: 800; letter-spacing: 0.3px;
        color: #ffffff; line-height: 1.15; text-shadow: 0 1px 2px rgba(0,0,0,0.3);
      }
      .ulke-tooltip-kita {
        display: inline-flex; align-items: center; gap: 4px;
        font-size: 11px; color: rgba(255,255,255,0.65);
        margin-top: 3px; font-weight: 500;
      }
      .ulke-tooltip-deger {
        margin-top: 10px; padding-top: 8px;
        border-top: 1px solid rgba(255,255,255,0.12);
        display: flex; align-items: baseline;
        justify-content: space-between; gap: 12px;
      }
      .ulke-tooltip-deger .deger {
        font-family: 'Outfit', sans-serif;
        font-size: 20px; font-weight: 800; color: #22d3ee;
        font-variant-numeric: tabular-nums; line-height: 1;
      }
      .ulke-tooltip-deger .deger-label {
        font-size: 9px; color: rgba(255,255,255,0.55);
        text-transform: uppercase; letter-spacing: 1.2px;
        font-weight: 600; white-space: nowrap;
      }
      .ulke-tooltip-mini { margin-top: 6px; display: grid; grid-template-columns: 1fr 1fr; gap: 4px 12px; }
      .ulke-tooltip-mini-row {
        display: flex; justify-content: space-between;
        font-size: 11px; color: rgba(255,255,255,0.75);
      }
      .ulke-tooltip-mini-row .lab { opacity: 0.6; }
      .ulke-tooltip-mini-row .val { font-weight: 700; color: #fff; }

      /* === DETAY PANELI === */
      .detay-kart {
        background: #fff; border-radius: 12px;
        box-shadow: 0 1px 4px rgba(0,0,0,0.06);
        overflow: hidden; margin: 0;
        font-family: 'Plus Jakarta Sans', sans-serif;
      }
      .detay-kart-header {
        background: linear-gradient(135deg,#1a1a2e 0%,#3b3b5c 100%);
        color: #fff; padding: 12px 14px;
      }
      .detay-kart-baslik { font-size: 15px; font-weight: 800; letter-spacing: 0.3px; }
      .detay-kart-altyazi { font-size: 10px; opacity: 0.7; margin-top: 2px; }
      .detay-kart-body { padding: 12px 14px; }
      .detay-kart-stat {
        display: flex; justify-content: space-between; align-items: center;
        padding: 4px 0; font-size: 12px;
      }
      .detay-kart-stat .lab { color: #64748b; cursor: help; }
      .detay-kart-stat .val { color: #1a1a2e; font-weight: 700; }

      /* Haritada secili metrik -> detayda vurgu */
      .detay-kart-stat.aktif-metrik {
        position: relative;
        margin: 4px -10px;
        padding: 6px 12px 6px 14px;
        background: linear-gradient(90deg, #ecfdf5 0%, #f0fdf4 100%);
        border-left: 3px solid #10b981;
        border-radius: 8px;
        animation: aktifGlow 0.35s ease-out;
      }
      .detay-kart-stat.aktif-metrik .lab { color: #047857; font-weight: 700; }
      .detay-kart-stat.aktif-metrik .val { color: #047857; }
      .detay-kart-stat.aktif-metrik::after {
        content: 'SECILI';
        position: absolute; top: -7px; right: 8px;
        background: linear-gradient(135deg, #10b981, #059669);
        color: #fff; font-size: 8px; font-weight: 800;
        letter-spacing: 0.06em; padding: 2px 7px;
        border-radius: 999px;
        box-shadow: 0 2px 6px rgba(16,185,129,0.35);
      }
      .mini-card.aktif-metrik {
        outline: 2px solid #10b981;
        outline-offset: 1px;
        box-shadow: 0 4px 12px rgba(16,185,129,0.25);
        transform: translateY(-1px);
        animation: aktifGlow 0.35s ease-out;
      }
      @keyframes aktifGlow {
        from { transform: translateY(2px); opacity: 0.6; }
        to   { transform: translateY(0);   opacity: 1; }
      }

      .detay-kart-grid2 { display: flex; gap: 8px; margin-bottom: 10px; }
      .detay-kart-grid2 > div { flex: 1; border-radius: 8px; padding: 8px 10px; transition: all 0.2s ease; }
      .detay-kart-grid2 .mini-lab {
        font-size: 9px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.5px;
      }
      .detay-kart-grid2 .mini-val { font-size: 14px; color: #1a1a2e; font-weight: 800; }
      .detay-bos {
        padding: 22px 14px; background: #f8fafc;
        border-radius: 12px; border: 1px dashed #cbd5e1;
        text-align: center; margin: 0;
      }
      .detay-bos-ikon { font-size: 28px; margin-bottom: 6px; }
      .detay-bos-mesaj { color: #64748b; font-size: 12px; font-weight: 500; line-height: 1.5; }
      .scorecard-rozet {
        display: inline-flex; align-items: center; gap: 5px;
        margin-top: 8px; padding: 4px 10px;
        color: #fff; border-radius: 999px;
        font-size: 10px; font-weight: 700; letter-spacing: 0.4px;
      }

      /* Dropdown'lar kart icinde kirpilmasin */
      .card, .card-body, .bslib-card { overflow: visible !important; }
      .selectize-dropdown { z-index: 99999 !important; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:connected', function() {
        if (typeof Shiny === 'undefined') return;
        Shiny.addCustomMessageHandler('updateMapColors', function(msg) {
          console.log('[KS] updateMapColors aldi: ', (msg.ids||[]).length,
                      'ulke, ilk tip:', (msg.tooltips||[''])[0].substring(0,80));
          var w = HTMLWidgets.find('#' + msg.map_id);
          if (!w || typeof w.getMap !== 'function') {
            console.warn('[KS] harita widget bulunamadi');
            return;
          }
          var map = w.getMap();
          if (!map) { console.warn('[KS] map nesnesi yok'); return; }
          if (!msg.ids || !msg.colors) { console.warn('[KS] ids/colors yok'); return; }

          var byId = {};
          for (var i = 0; i < msg.ids.length; i++) {
            byId[msg.ids[i]] = {
              color: msg.colors[i],
              tip: msg.tooltips ? msg.tooltips[i] : null
            };
          }
          var tipOpts = { className: 'ulke-tooltip-wrap', sticky: true, direction: 'auto' };
          var sayilar = { eslesmiş: 0, renk: 0, tip: 0 };
          map.eachLayer(function(layer) {
            var lid = layer.options && layer.options.layerId;
            if (lid == null) return;
            var u = byId[lid];
            if (!u) return;
            sayilar.eslesmiş++;
            if (typeof layer.setStyle === 'function') {
              layer.setStyle({ fillColor: u.color });
              sayilar.renk++;
            }
            if (u.tip != null) {
              try {
                if (typeof layer.unbindTooltip === 'function') layer.unbindTooltip();
                if (typeof layer.bindTooltip === 'function') {
                  layer.bindTooltip(u.tip, tipOpts);
                  sayilar.tip++;
                }
              } catch (e) { console.warn('[KS] tooltip hatasi:', e.message); }
            }
          });
          console.log('[KS] guncellendi:', sayilar);
        });
      });
    "))
  ),

  ## =================== TAB 1: HARITA ===================
  nav_panel(
    "Harita", value = "harita",
    icon = bsicons::bs_icon("globe-americas"),
    layout_sidebar(
      sidebar = sidebar(
        width = 340, padding = 14, open = TRUE,
        title = tagList(bsicons::bs_icon("sliders"), HTML("&nbsp;Renklendirme")),
        bg = "transparent",
        tags$div(style = "font-weight:700;font-size:12px;color:#334155;text-transform:uppercase;letter-spacing:0.04em;margin-bottom:6px;",
                 tagList(bsicons::bs_icon("info-circle"), " Secili Ulke Detaylari")),
        uiOutput("anaharita_detay"),
        tags$hr(style = "margin:10px 0; border-color:#e2e8f0;"),
        tags$div(class = "metrik-intro",
          tags$div(class = "metrik-intro-icon", bsicons::bs_icon("palette")),
          tags$div(
            tags$div(class = "metrik-intro-baslik", "Gosterge sec"),
            tags$div(class = "metrik-intro-alt",
                     "Ulkeler asagida sectiginiz metrige gore renklenecek.")
          )
        ),
        tags$div(class = "metrik-secici",
          radioButtons(
            "anaharita_metrik", NULL,
            choiceNames = list(
              tagList(tags$span(class = "metrik-cat cat-risk",
                                bsicons::bs_icon("shield-exclamation")),
                      tags$span(class = "metrik-baslik", "Cevresel Risk Skoru"),
                      tags$span(class = "metrik-rozet rozet-risk", "RISK"),
                      tags$div(class = "metrik-aciklama",
                               "Karbon, hava kirliligi, iklim, HDI, yesil alan ve yenilenebilir enerjinin agirlikli birlesimi. 0-1, yuksek = daha riskli")),
              tagList(tags$span(class = "metrik-cat cat-hdi",
                                bsicons::bs_icon("people-fill")),
                      tags$span(class = "metrik-baslik", "Insani Gelisim Endeksi (HDI)"),
                      tags$span(class = "metrik-rozet rozet-hdi", "INSAN"),
                      tags$div(class = "metrik-aciklama",
                               "0-1 arasi, yuksek = daha gelismis")),
              tagList(tags$span(class = "metrik-cat cat-env",
                                bsicons::bs_icon("cloud-haze2-fill")),
                      tags$span(class = "metrik-baslik", "Karbon Salimi (Mt CO2)"),
                      tags$span(class = "metrik-rozet rozet-env", "CEVRE"),
                      tags$div(class = "metrik-aciklama",
                               "Ulkenin yillik toplam CO2 salinimi (Dunya Bankasi)")),
              tagList(tags$span(class = "metrik-cat cat-demo",
                                bsicons::bs_icon("people")),
                      tags$span(class = "metrik-baslik", "Toplam Nufus (Milyon)"),
                      tags$span(class = "metrik-rozet rozet-demo", "DEMO"),
                      tags$div(class = "metrik-aciklama",
                               "Ulke nufusu (Dunya Bankasi en guncel veri)")),
              tagList(tags$span(class = "metrik-cat cat-env",
                                bsicons::bs_icon("wind")),
                      tags$span(class = "metrik-baslik", "Hava Kirliligi (PM2.5)"),
                      tags$span(class = "metrik-rozet rozet-env", "CEVRE"),
                      tags$div(class = "metrik-aciklama",
                               "Kategorik renkli (Iyi / Orta / Kotu / Tehlikeli)")),
              tagList(tags$span(class = "metrik-cat cat-tech",
                                bsicons::bs_icon("wifi")),
                      tags$span(class = "metrik-baslik", "Internet Erisimi (%)"),
                      tags$span(class = "metrik-rozet rozet-tech", "TEKNO"),
                      tags$div(class = "metrik-aciklama",
                               "Nufusun yuzde kaci internete erisiyor")),
              tagList(tags$span(class = "metrik-cat cat-env",
                                bsicons::bs_icon("lightning-charge-fill")),
                      tags$span(class = "metrik-baslik", "Yenilenebilir Enerji (%)"),
                      tags$span(class = "metrik-rozet rozet-env", "CEVRE"),
                      tags$div(class = "metrik-aciklama",
                               "Toplam enerjide yenilenebilirin payi")),
              tagList(tags$span(class = "metrik-cat cat-env",
                                bsicons::bs_icon("tree-fill")),
                      tags$span(class = "metrik-baslik", "Yesil/Orman Alan (%)"),
                      tags$span(class = "metrik-rozet rozet-env", "CEVRE"),
                      tags$div(class = "metrik-aciklama",
                               "Ulke yuzolcumunde orman/yesil alan orani"))
            ),
            choiceValues = c("Risk_Skoru", "HDI", "Toplam_CO2",
                              "Toplam_Nufus", "PM25", "Internet_Erisim",
                              "Yenilenebilir_Enerji", "Yesil_Alan"),
            selected = "Risk_Skoru"
          )
        ),
        tags$hr(style = "margin:10px 0; border-color:#e2e8f0;"),
        checkboxInput("anaharita_il_goster",
                      tagList(bsicons::bs_icon("geo-alt-fill"),
                              " Turkiye il sinirlarini de goster"),
                      value = FALSE),
        tags$div(style = "font-size:11px;color:#64748b;margin-top:-4px;line-height:1.4;",
                 "Acarsaniz Turkiye 81 il bazinda secili metrige gore renklenecek.")
      ),
      card(
        full_screen = TRUE,
        card_header(tagList(bsicons::bs_icon("map"),
                            tags$span(style="margin-left:6px;",
                                      "Interaktif Dunya Haritasi"))),
        leafletOutput("anaharita", height = "calc(100vh - 200px)")
      )
    )
  ),

  ## =================== TAB 2: VERI TABLOSU ===================
  nav_panel(
    "Veri Tablosu", value = "tablo",
    icon = bsicons::bs_icon("table"),
    tags$div(style = "padding:14px;",
      card(
        full_screen = TRUE,
        card_header(tagList(bsicons::bs_icon("database"),
                            tags$span(style="margin-left:6px;",
                                      "Tum Sehir Verisi"))),
        DTOutput("ham_tablo")
      )
    )
  ),

  ## =================== TAB 7: HAKKINDA ===================
  nav_panel(
    "Hakkinda", value = "hakkinda",
    icon = bsicons::bs_icon("info-circle"),
    tags$div(style = "padding:18px;max-width:1100px;margin:0 auto;",

      ## --- Baslik karti ---
      card(
        card_body(
          tags$div(
            style = "display:flex;align-items:center;gap:14px;",
            tags$span(style = "font-size:42px;", HTML("&#127758;")),
            tags$div(
              tags$h2(style = "margin:0;font-weight:800;letter-spacing:-0.5px;",
                      "Kuresel Sistem Projesi"),
              tags$p(style = "margin:4px 0 0;color:#64748b;font-size:14px;",
                     "Dunya sehirlerinin cevre, ekonomi ve insani gelisme verilerini ",
                     "interaktif olarak kesfedin.")
            )
          )
        )
      ),

      tags$div(style = "height:14px;"),

      ## --- Proje hakkinda + amac ---
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header(tagList(bsicons::bs_icon("book"),
                              tags$span(style="margin-left:6px;",
                                        "Proje Hakkinda"))),
          card_body(
            tags$p(
              "Bu Shiny uygulamasi, 50 buyuk dunya sehrinin ",
              tags$b("nufus, GSYIH, CO2 emisyonu, hava kalitesi (PM2.5), ",
                     "insani gelisme endeksi (HDI), yenilenebilir enerji oranlari, ",
                     "yesil alan ve internet erisim"),
              " gibi gostergelerini bir araya getirir."
            ),
            tags$p(
              "Cografi Bilgi Sistemleri (CBS) ve R tabanli istatistiksel analiz ",
              "yontemleri kullanilarak gelistirilmistir. Amac, dunya genelindeki ",
              "surdurulebilirlik ve gelisme dinamiklerini gorsel olarak ortaya koymaktir."
            )
          )
        ),
        card(
          card_header(tagList(bsicons::bs_icon("bullseye"),
                              tags$span(style="margin-left:6px;",
                                        "Amac"))),
          card_body(
            tags$ul(style = "padding-left:18px;line-height:1.8;margin:0;",
              tags$li("Sehirler arasi karsilastirilabilir gostergeler sunmak"),
              tags$li("Cevresel risk ve gelisme arasindaki iliskiyi gormek"),
              tags$li("Zaman icindeki egilimleri (2010-2024) izlemek"),
              tags$li("Politika ve karar destek icin ipuclari uretmek")
            )
          )
        )
      ),

      tags$div(style = "height:14px;"),

      ## --- Sekme rehberi ---
      card(
        card_header(tagList(bsicons::bs_icon("compass"),
                            tags$span(style="margin-left:6px;",
                                      "Sekme Rehberi"))),
        card_body(
          tags$div(
            style = "display:grid;grid-template-columns:repeat(auto-fit,minmax(260px,1fr));gap:12px;",
            tags$div(style = "padding:12px;border-left:3px solid #06b6d4;background:#f8fafc;border-radius:6px;",
              tags$h6(style="margin:0 0 4px;font-weight:700;", "Harita"),
              tags$p(style="margin:0;font-size:13px;color:#475569;",
                     "Ulke bazli interaktif Leaflet haritasi, metrik secimi.")),
            tags$div(style = "padding:12px;border-left:3px solid #ec4899;background:#f8fafc;border-radius:6px;",
              tags$h6(style="margin:0 0 4px;font-weight:700;", "Veri Tablosu"),
              tags$p(style="margin:0;font-size:13px;color:#475569;",
                     "Tum ham verilere filtreli erisim ve siralama."))
          )
        )
      ),

      tags$div(style = "height:14px;"),

      ## --- Veri kaynagi + teknoloji ---
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(tagList(bsicons::bs_icon("database-check"),
                              tags$span(style="margin-left:6px;",
                                        "Veri Kaynagi"))),
          card_body(
            tags$ul(style = "padding-left:18px;line-height:1.7;margin:0;",
              tags$li("Dunya Bankasi gostergeleri"),
              tags$li("BM Insani Gelisme Endeksi (HDI)"),
              tags$li("WHO hava kalitesi veritabani"),
              tags$li("OurWorldInData cevre verileri"),
              tags$li(tags$em("50 sehir x 15+ degisken, 2010-2024")))
          )
        ),
        card(
          card_header(tagList(bsicons::bs_icon("code-slash"),
                              tags$span(style="margin-left:6px;",
                                        "Teknoloji"))),
          card_body(
            tags$ul(style = "padding-left:18px;line-height:1.7;margin:0;",
              tags$li(tags$b("R"), " - veri analizi ve istatistik"),
              tags$li(tags$b("Shiny + bslib"), " - web arayuzu"),
              tags$li(tags$b("Leaflet"), " - interaktif harita"),
              tags$li(tags$b("Plotly + ggplot2"), " - grafikler"),
              tags$li(tags$b("DT, dplyr, tidyr"), " - veri islem"))
          )
        )
      ),

      tags$div(style = "height:18px;"),

      ## --- Footer ---
      tags$div(
        style = "text-align:center;padding:18px;color:#94a3b8;font-size:12px;",
        HTML("&copy; 2026 Kuresel Sistem Projesi &middot; R / CBS ile gelistirildi")
      )
    )
  ),

  nav_spacer()
)


## ============================================================
## SERVER
## ============================================================

server <- function(input, output, session) {

  ## ============================================================
  ## ANA HARITA (Tab: harita) — modern polygon-based, attigi koddaki
  ## interaktif harita stilinde. Tooltip karti, yil rozeti, click->detay,
  ## metrik degisince hizli renk guncelleme (sendCustomMessage).
  ## ============================================================

  ## Secili ulke (haritada tiklananin iso_a3'u)
  secili_ulke_iso <- reactiveVal(NA_character_)

  ## Metrik metadata (etiket + format + renk paleti tipi)
  ANAHARITA_METRIK_META <- list(
    Risk_Skoru = list(etiket = "Cevresel Risk Skoru", fmt = function(v) format(round(v, 3), nsmall = 3),
                      pal_tip = "YlOrRd", birim = ""),
    HDI = list(etiket = "Insani Gelisim (HDI)", fmt = function(v) format(round(v, 3), nsmall = 3),
               pal_tip = "RdYlGn", birim = ""),
    Toplam_CO2 = list(etiket = "Karbon Salimi", fmt = function(v) format(round(v, 0), big.mark = ","),
                      pal_tip = "Reds", birim = "Mt CO2"),
    Toplam_Nufus = list(etiket = "Toplam Nufus", fmt = function(v) format(round(v, 1), nsmall = 1),
                        pal_tip = "Reds", birim = "milyon"),
    PM25 = list(etiket = "Hava Kirliligi (PM2.5)", fmt = function(v) format(round(v, 1), nsmall = 1),
                pal_tip = "YlOrRd", birim = "ug/m3"),
    Internet_Erisim = list(etiket = "Internet Erisimi", fmt = function(v) round(v, 1),
                           pal_tip = "RdYlGn", birim = "%"),
    Yenilenebilir_Enerji = list(etiket = "Yenilenebilir Enerji", fmt = function(v) round(v, 1),
                                pal_tip = "RdYlGn", birim = "%"),
    Yesil_Alan = list(etiket = "Yesil/Orman Alan", fmt = function(v) round(v, 1),
                      pal_tip = "RdYlGn", birim = "%")
  )

  ## Tooltip kartini olustur (modern, 6 metrikli)
  anaharita_tooltip <- function(sf_data, secili_metrik) {
    meta <- ANAHARITA_METRIK_META[[secili_metrik]]
    secili_deger <- sf_data[[secili_metrik]]

    ## Ulke -> Kita lookup (coropleth_data'da continent kolonu yok)
    ulke_isim <- if ("Ulke" %in% names(sf_data)) as.character(sf_data$Ulke) else
                  rep(NA_character_, nrow(sf_data))
    kita_vec <- ULKE_KITA_MAP[ulke_isim]

    ## Kategori rozeti: secili metrige gore "Iyi / Orta / Kotu" gibi etiket
    kategori_rozeti <- function(metrik, v) {
      if (is.na(v)) return("")
      info <- list(metin = NA_character_, renk = "#94a3b8")
      if (metrik == "PM25") {
        if      (v < 12)  info <- list(metin = "Iyi",          renk = "#10b981")
        else if (v < 35)  info <- list(metin = "Orta",         renk = "#f59e0b")
        else if (v < 55)  info <- list(metin = "Kotu",         renk = "#f97316")
        else if (v < 150) info <- list(metin = "Tehlikeli",    renk = "#ef4444")
        else              info <- list(metin = "Cok Tehlikeli",renk = "#7c1d1d")
      } else if (metrik == "Risk_Skoru") {
        if      (v < 0.25) info <- list(metin = "Dusuk Risk",  renk = "#10b981")
        else if (v < 0.50) info <- list(metin = "Orta Risk",   renk = "#06b6d4")
        else if (v < 0.75) info <- list(metin = "Yuksek Risk", renk = "#f59e0b")
        else               info <- list(metin = "Kritik Risk", renk = "#ef4444")
      } else if (metrik == "HDI") {
        if      (v < 0.55) info <- list(metin = "Dusuk Gelisim",  renk = "#ef4444")
        else if (v < 0.70) info <- list(metin = "Orta Gelisim",   renk = "#f59e0b")
        else if (v < 0.80) info <- list(metin = "Yuksek Gelisim", renk = "#06b6d4")
        else               info <- list(metin = "Cok Yuksek",     renk = "#10b981")
      } else if (metrik %in% c("Internet_Erisim", "Yenilenebilir_Enerji", "Yesil_Alan")) {
        if      (v < 25) info <- list(metin = "Dusuk",  renk = "#ef4444")
        else if (v < 50) info <- list(metin = "Orta",   renk = "#f59e0b")
        else if (v < 75) info <- list(metin = "Iyi",    renk = "#06b6d4")
        else             info <- list(metin = "Cok Iyi",renk = "#10b981")
      }
      if (is.na(info$metin)) return("")
      sprintf("<div style='margin-top:8px;display:inline-block;background:%s;color:#fff;padding:3px 10px;border-radius:999px;font-size:10px;font-weight:700;letter-spacing:0.4px;'>%s</div>",
              info$renk, info$metin)
    }

    etiketler <- vapply(seq_len(nrow(sf_data)), function(i) {
      isim <- if (is.na(sf_data$name_long[i])) "-" else sf_data$name_long[i]
      kita <- if (i <= length(kita_vec) && !is.na(kita_vec[i])) kita_vec[i] else NA
      deger_str <- if (is.na(secili_deger[i])) "-"
                   else paste0(meta$fmt(secili_deger[i]),
                                if (nzchar(meta$birim)) paste0(" ", meta$birim) else "")

      kita_html <- if (is.na(kita)) "" else
        sprintf("<div class='ulke-tooltip-kita'>&#127757; %s</div>", hesc(kita))

      rozet_html <- kategori_rozeti(secili_metrik, secili_deger[i])

      sprintf(
        "<div class='ulke-tooltip-baslik'>%s</div>%s<div class='ulke-tooltip-deger'><div class='deger'>%s</div><div class='deger-label'>%s</div></div>%s",
        hesc(isim), kita_html, deger_str, hesc(meta$etiket), rozet_html
      )
    }, character(1))

    etiketler
  }

  ## Renk hesapla (metrige gore)
  anaharita_renkler <- function(sf_data, secili_metrik) {
    meta <- ANAHARITA_METRIK_META[[secili_metrik]]
    deger <- sf_data[[secili_metrik]]
    if (identical(secili_metrik, "PM25")) {
      ## AQI kategorik palet (WHO/EPA): Iyi / Orta / Kotu / Tehlikeli / Cok Tehlikeli
      aqi_bins   <- c(0, 12, 35, 55, 150, Inf)
      aqi_renk   <- c("#27ae60", "#f1c40f", "#e67e22", "#e74c3c", "#7d2424")
      pal <- colorBin(palette = aqi_renk, bins = aqi_bins,
                       domain = deger, na.color = "#dfe6e9", pretty = FALSE)
    } else {
      pal <- colorNumeric(meta$pal_tip, domain = deger, na.color = "#dfe6e9")
    }
    fill_renk <- pal(deger)
    fill_renk[is.na(fill_renk)] <- "#dfe6e9"
    list(pal = pal, fill_renk = fill_renk, deger = deger, meta = meta)
  }

  output$anaharita <- renderLeaflet({
    if (is.null(coropleth_data)) {
      return(
        leaflet() %>%
          setView(lng = 20, lat = 25, zoom = 2) %>%
          addProviderTiles(providers$CartoDB.Positron) %>%
          addControl(
            html = "<div style='background:#fff3cd;color:#856404;padding:14px 18px;
                    border-radius:6px;border:1px solid #ffeeba;font-family:Plus Jakarta Sans,Arial;
                    font-size:13px;box-shadow:0 2px 6px rgba(0,0,0,0.15);max-width:340px;'>
                    <b>Coropleth verisi yok.</b><br>
                    <code>data/coropleth_data.rds</code> dosyasi bulunamadi.</div>",
            position = "topright"
          )
      )
    }

    ## Iskelet: tiles + ulke isim katmani. Poligonlar observe'da cizilir.
    ## Pane'ler:
    ##   tilePane (200) - taban harita
    ##   overlayPane (400) - polygon'lar (default, click hedefi)
    ##   ulkeetiket (450, ozel) - etiket tile'i, pointer-events:none
    leaflet(options = leafletOptions(
        minZoom = 2, maxZoom = 8,
        worldCopyJump = FALSE,
        maxBounds = list(list(-85, -180), list(85, 180)),
        maxBoundsViscosity = 1.0
      )) %>%
      addMapPane("ulkeetiket", zIndex = 450) %>%
      addProviderTiles(providers$CartoDB.PositronNoLabels, group = "Aydinlik",
                       options = providerTileOptions(noWrap = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldStreetMap,       group = "Sokak",
                       options = providerTileOptions(noWrap = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldImagery,         group = "Uydu",
                       options = providerTileOptions(noWrap = TRUE)) %>%
      setView(lng = 20, lat = 25, zoom = 2) %>%
      addFullscreenControl() %>%
      ## Ulke isimleri custom pane'de — z=450 (polygon'larin ustunde),
      ## CSS pointer-events:none ile click ve hover poligona dusuyor.
      addProviderTiles(
        providers$CartoDB.PositronOnlyLabels,
        options = providerTileOptions(opacity = 0.95, pane = "ulkeetiket")
      ) %>%
      addLayersControl(
        baseGroups = c("Aydinlik", "Sokak", "Uydu"),
        overlayGroups = c("ulkeler"),
        options = layersControlOptions(collapsed = TRUE)
      )
  })

  ## ---- Metrik onbellegi: her metrik icin tooltip+renk+legend bir kez hesapla ----
  ## Boylece metrik degistirme aninda gerceklesir.
  .metrik_onbellek <- new.env(parent = emptyenv())

  metrik_paketle <- function(metrik) {
    if (!is.null(.metrik_onbellek[[metrik]])) return(.metrik_onbellek[[metrik]])
    if (is.null(coropleth_data)) return(NULL)
    r  <- anaharita_renkler(coropleth_data, metrik)
    et <- anaharita_tooltip(coropleth_data, metrik)
    paket <- list(
      ids      = as.character(coropleth_data$iso_a3),
      colors   = as.character(r$fill_renk),
      tooltips = vapply(et, as.character, character(1)),
      pal      = r$pal,
      deger    = r$deger,
      meta     = r$meta
    )
    .metrik_onbellek[[metrik]] <- paket
    paket
  }

  ## --- Tek kaynak: metrik degisince poligonlari yeniden ciz ---
  observe({
    if (is.null(coropleth_data)) {
      cat("[KS] coropleth_data NULL — poligon cizilmiyor\n"); return()
    }
    metrik <- input$anaharita_metrik
    if (is.null(metrik) || !(metrik %in% names(ANAHARITA_METRIK_META))) {
      cat("[KS] metrik gecersiz:", metrik, "\n"); return()
    }
    cat("[KS] Observe firing — metrik:", metrik, "polygon sayisi:", nrow(coropleth_data), "\n")

    paket <- tryCatch(metrik_paketle(metrik), error = function(e) {
      cat("[KS] metrik_paketle hatasi:", conditionMessage(e), "\n")
      NULL
    })
    if (is.null(paket)) return()
    cat("[KS] Paket OK — ids:", length(paket$ids),
        " colors:", length(paket$colors),
        " tips:", length(paket$tooltips), "\n")

    ## UTF-8 sertlestirme: invalid byte'lar tooltip-render'da JS exception
    ## firlatiyor (Leaflet _updateContent appendChild'a Node degil obje
    ## gonderiyor) ve poligon event-chain'ini koparıp click'i oldurur.
    ## from="UTF-8" to="UTF-8" no-op olabildigi icin once latin1 roundtrip
    ## sonra validUTF8 kontrolu yapip bozuk satirlari fallback ile degistir.
    bozuk_say <- 0
    tooltips_utf8 <- vapply(seq_along(paket$tooltips), function(i) {
      x <- paket$tooltips[i]
      if (is.null(x) || is.na(x) || !is.character(x)) {
        bozuk_say <<- bozuk_say + 1; return("Veri yok")
      }
      ## Latin1 -> UTF-8 roundtrip ile invalid byte'lari sil
      y <- iconv(x, from = "UTF-8", to = "UTF-8", sub = "")
      if (is.na(y) || !validUTF8(y)) {
        y <- iconv(x, from = "latin1", to = "UTF-8", sub = "")
      }
      if (is.na(y) || !nzchar(y)) {
        bozuk_say <<- bozuk_say + 1; return("Veri yok")
      }
      Encoding(y) <- "UTF-8"; y
    }, character(1))
    etiket_html <- lapply(tooltips_utf8, htmltools::HTML)
    cat("[KS] etiket sayisi:", length(etiket_html),
        " bozuk:", bozuk_say,
        " ilk etiket uzunlugu:", nchar(tooltips_utf8[1]), "\n")

    leafletProxy("anaharita") %>%
      clearGroup("ulkeler") %>%
      addPolygons(
        data = coropleth_data, group = "ulkeler",
        layerId = ~iso_a3,
        fillColor = paket$colors,
        weight = 0.8, color = "#334155",
        opacity = 0.55, fillOpacity = 1,
        label = etiket_html,
        labelOptions = labelOptions(className = "ulke-tooltip-wrap",
                                     textsize = "12px",
                                     sticky = FALSE,
                                     direction = "auto"),
        highlightOptions = highlightOptions(weight = 2.5, color = "#ffffff",
                                            fillOpacity = 1, bringToFront = TRUE)
      ) %>%
      removeControl("legend") %>%
      addLegend(
        layerId = "legend",
        position = "bottomright", pal = paket$pal, values = paket$deger,
        title = paket$meta$etiket, opacity = 0.9, na.label = "Veri yok"
      )
  })

  ## --- Polygon click -> secili ulke ---
  observeEvent(input$anaharita_shape_click, {
    click <- input$anaharita_shape_click
    if (is.null(click$id)) return()
    mevcut <- isolate(secili_ulke_iso())
    if (!is.na(mevcut) && identical(mevcut, click$id)) {
      secili_ulke_iso(NA_character_)
    } else {
      secili_ulke_iso(click$id)
    }
  })

  ## --- Detay paneli (sol sidebar) ---
  output$anaharita_detay <- renderUI({
    iso <- secili_ulke_iso()
    if (is.null(coropleth_data)) {
      return(tags$div(class = "detay-bos",
                      tags$div(class = "detay-bos-ikon", HTML("&#9888;")),
                      tags$div(class = "detay-bos-mesaj",
                               "Coropleth verisi yok. Once 05_coropleth_uret.R betigini calistirin.")))
    }
    if (is.na(iso)) {
      return(tags$div(class = "detay-bos",
                      tags$div(class = "detay-bos-ikon", HTML("&#127757;")),
                      tags$div(class = "detay-bos-mesaj",
                               "Haritada bir ulkeye tiklayinca",
                               tags$br(),
                               "tum gostergeleri burada gorursunuz")))
    }
    df_full <- as.data.frame(coropleth_data)
    idx <- which(df_full$iso_a3 == iso)
    if (length(idx) == 0) return(NULL)
    row <- df_full[idx[1], ]

    ## Kita: veri'den lookup (coropleth_data'da continent yok)
    kita_str <- if (!is.null(row$Ulke) && length(row$Ulke) > 0 &&
                    !is.na(row$Ulke) && row$Ulke %in% names(ULKE_KITA_MAP)) {
                  unname(ULKE_KITA_MAP[row$Ulke])
                } else "-"

    fmt_n <- function(v, dec = 2) {
      if (is.na(v)) return("-")
      format(round(v, dec), nsmall = dec, big.mark = ",")
    }
    fmt_i <- function(v) {
      if (is.na(v)) return("-")
      format(round(v), big.mark = ",")
    }

    ## Risk scorecard (kategori + renk)
    risk_skoru <- if ("Risk_Skoru" %in% names(row)) row$Risk_Skoru else NA
    if (is.na(risk_skoru)) {
      kategori <- "Veri yok"; renk <- "#64748b"; ikon <- HTML("&#9898;")
    } else if (risk_skoru >= 0.75) {
      kategori <- "Kritik";    renk <- "#dc2626"; ikon <- HTML("&#9888;")
    } else if (risk_skoru >= 0.50) {
      kategori <- "Yuksek";    renk <- "#f59e0b"; ikon <- HTML("&#9889;")
    } else if (risk_skoru >= 0.25) {
      kategori <- "Orta";      renk <- "#3b82f6"; ikon <- HTML("&#9432;")
    } else {
      kategori <- "Dusuk";     renk <- "#22c55e"; ikon <- HTML("&#9989;")
    }

    ## Haritada secili metrik (vurgulama icin)
    sel_metrik <- input$anaharita_metrik
    if (is.null(sel_metrik)) sel_metrik <- ""

    ## Tek kaynak: harita tooltip ile birebir ayni formatlama
    fmt_metrik <- function(metrik_key) {
      meta <- ANAHARITA_METRIK_META[[metrik_key]]
      if (is.null(meta)) return("-")
      v <- row[[metrik_key]]
      if (is.null(v) || length(v) == 0 || is.na(v)) return("-")
      paste0(meta$fmt(v),
             if (nzchar(meta$birim)) paste0(" ", meta$birim) else "")
    }

    aktif_class <- function(metrik_key)
      if (identical(metrik_key, sel_metrik)) "detay-kart-stat aktif-metrik"
      else "detay-kart-stat"

    aktif_mini_class <- function(metrik_key)
      if (identical(metrik_key, sel_metrik)) "mini-card aktif-metrik"
      else "mini-card"

    tags$div(
      class = "detay-kart",
      tags$div(
        class = "detay-kart-header",
        tags$div(class = "detay-kart-baslik",
                 if (is.na(row$name_long)) row$iso_a3 else row$name_long),
        tags$div(class = "detay-kart-altyazi",
                 paste0(kita_str, " - Guncel veri")),
        tags$div(
          class = "scorecard-rozet",
          style = paste0("background:", renk, ";"),
          tags$span(ikon), " Risk: ", kategori
        )
      ),
      tags$div(
        class = "detay-kart-body",
        tags$div(
          class = "detay-kart-grid2",
          tags$div(
            class = aktif_mini_class("Toplam_Nufus"),
            style = "background:#fef2f6;",
            tags$div(class = "mini-lab", style = "color:#cc4778;", "TOPLAM NUFUS"),
            tags$div(class = "mini-val", fmt_metrik("Toplam_Nufus")),
            tags$div(style = "font-size:9px;color:#94a3b8;margin-top:2px;",
                     "Veriden ozet")
          ),
          tags$div(
            class = aktif_mini_class("Toplam_CO2"),
            style = "background:#f0fdf4;",
            tags$div(class = "mini-lab", style = "color:#065f46;", "KARBON SALIMI"),
            tags$div(class = "mini-val", fmt_metrik("Toplam_CO2")),
            tags$div(style = "font-size:9px;color:#94a3b8;margin-top:2px;",
                     "CO2 toplami")
          )
        ),
        tags$div(class = aktif_class("HDI"),
                 tags$span(class = "lab", title = "Insani Gelisim Endeksi (0-1, yuksek=iyi)",
                           "Insani Gelisim (HDI)"),
                 tags$span(class = "val", fmt_metrik("HDI"))),
        tags$div(class = aktif_class("Risk_Skoru"),
                 tags$span(class = "lab",
                           title = "Karbon, hava kirliligi, iklim, HDI, yesil alan ve yenilenebilirin agirlikli birlesimi (0-1, yuksek=riskli)",
                           "Cevresel Risk"),
                 tags$span(class = "val", fmt_metrik("Risk_Skoru"))),
        tags$div(class = aktif_class("PM25"),
                 tags$span(class = "lab", title = "Hava Kirliligi (mikrogram/m3)",
                           "Hava Kirliligi (PM2.5)"),
                 tags$span(class = "val", fmt_metrik("PM25"))),
        tags$div(class = aktif_class("Yenilenebilir_Enerji"),
                 tags$span(class = "lab", title = "Toplam enerjide yenilenebilirin payi",
                           "Yenilenebilir Enerji"),
                 tags$span(class = "val", fmt_metrik("Yenilenebilir_Enerji"))),
        tags$div(class = aktif_class("Yesil_Alan"),
                 tags$span(class = "lab", title = "Ulke yuzolcumunde orman/yesil alan orani",
                           "Yesil/Orman Alan"),
                 tags$span(class = "val", fmt_metrik("Yesil_Alan"))),
        tags$div(class = aktif_class("Internet_Erisim"),
                 tags$span(class = "lab", title = "Internet erisimi olan nufus yuzdesi",
                           "Internet Erisimi"),
                 tags$span(class = "val", fmt_metrik("Internet_Erisim"))),
        if ("Sehir_Sayisi" %in% names(row) && !is.na(row$Sehir_Sayisi))
          tags$div(class = "detay-kart-stat",
                   style = "border-top:1px dashed #f0f0f0;margin-top:6px;padding-top:6px;",
                   tags$span(class = "lab", "Veride sehir sayisi"),
                   tags$span(class = "val", as.integer(row$Sehir_Sayisi)))
      )
    )
  })

  ## --- Turkiye il sinirlari toggle ---
  observe({
    goster <- isTRUE(input$anaharita_il_goster)
    proxy <- leafletProxy("anaharita")
    if (!goster || is.null(admin1_data)) {
      proxy %>% clearGroup("turkiye_iller")
      return()
    }

    ## Turkiye admin1'lerini al (admin == "Turkey" + secili metrige gore renklendir)
    metrik <- input$anaharita_metrik
    if (is.null(metrik)) metrik <- "Risk_Skoru"
    ## Toplam_CO2/Toplam_Nufus admin1'de farkli isimle: CO2 ve Nufus
    sehir_metrik <- switch(metrik,
                            "Toplam_CO2"   = "CO2",
                            "Toplam_Nufus" = "Nufus",
                            metrik)
    if (!(sehir_metrik %in% names(admin1_data))) return()

    tr <- admin1_data[!is.na(admin1_data$admin) &
                       admin1_data$admin == "Turkey" &
                       !is.na(admin1_data[[sehir_metrik]]), ]
    if (nrow(tr) == 0) return()

    meta <- ANAHARITA_METRIK_META[[metrik]]
    pal_tr <- colorNumeric(meta$pal_tip, domain = tr[[sehir_metrik]],
                            na.color = "#dfe6e9")
    fill_tr <- pal_tr(tr[[sehir_metrik]])

    tr_etiket <- vapply(seq_len(nrow(tr)), function(i) {
      sprintf(
        "<div class='ulke-tooltip-baslik'>%s ili</div><div class='ulke-tooltip-kita'>Turkiye</div><div class='ulke-tooltip-deger'><div class='deger'>%s</div><div class='deger-label'>%s</div></div>",
        hesc(tr$name[i]),
        format(round(tr[[sehir_metrik]][i], 2), big.mark = ","),
        hesc(meta$etiket)
      )
    }, character(1))

    proxy %>%
      clearGroup("turkiye_iller") %>%
      addPolygons(
        data = tr, group = "turkiye_iller",
        fillColor = fill_tr, fillOpacity = 0.85,
        weight = 0.7, color = "#7f8c8d", opacity = 0.7,
        label = lapply(tr_etiket, htmltools::HTML),
        labelOptions = labelOptions(className = "ulke-tooltip-wrap", textsize = "12px",
                                    sticky = FALSE),
        highlightOptions = highlightOptions(weight = 2.5, color = "#f1c40f",
                                            fillOpacity = 0.95, bringToFront = TRUE)
      )
  })

  ## --- Veri tablosu ---
  output$ham_tablo <- renderDT({
    datatable(
      veri[, c("Sehir", "Ulke", "Kita", "Nufus", "GSYIH",
                          "CO2", "HDI", "PM25", "Yenilenebilir_Enerji",
                          "Yesil_Alan", "Internet_Erisim",
                          "Risk_Yeni", "Risk_Skoru", "Analiz_Grubu")],
      options = list(pageLength = 15, scrollX = TRUE),
      rownames = FALSE,
      filter = "top"
    ) %>%
      formatRound(c("Risk_Skoru", "HDI"), 3) %>%
      formatStyle("Risk_Yeni",
                  backgroundColor = styleEqual(
                    names(RISK_RENK), unname(RISK_RENK)),
                  color = "white", fontWeight = "bold")
  })
}

## ============================================================
## YARDIMCI: HTML Escape (popup XSS / quote ariza koruma)
## ============================================================
## Kullanici-degisken stringlerini popup HTML'inde saklamadan once.
## Cote d'Ivoire gibi apostrof, quote, < > & olunca popup bozulur.
hesc <- function(x) {
  if (length(x) == 0) return(x)
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  x <- gsub(">", "&gt;",  x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&#39;",   x, fixed = TRUE)
  x
}

## ============================================================
## YARDIMCI: Inline SVG Sparkline
## ============================================================
sparkline_svg <- function(degerler, genislik = 90, yukseklik = 26,
                          renk = "#2980b9", dolgu = "#3498db22") {
  n <- length(degerler)
  if (n < 2 || all(is.na(degerler))) return("")
  min_d <- min(degerler, na.rm = TRUE)
  max_d <- max(degerler, na.rm = TRUE)
  rng   <- max(max_d - min_d, 1e-9)
  xs <- seq(0, genislik, length.out = n)
  ys <- yukseklik - ((degerler - min_d) / rng) * (yukseklik - 4) - 2
  cizgi_d <- paste0("M", paste(round(xs, 1), round(ys, 1), sep = ",", collapse = " L"))
  alan_d  <- paste0(cizgi_d, " L", round(xs[n], 1), ",", yukseklik,
                    " L", round(xs[1], 1), ",", yukseklik, " Z")
  paste0(
    "<svg width='", genislik, "' height='", yukseklik,
    "' xmlns='http://www.w3.org/2000/svg'>",
    "<path d='", alan_d, "' fill='", dolgu, "'/>",
    "<path d='", cizgi_d, "' stroke='", renk, "' stroke-width='1.5' fill='none'/>",
    "<circle cx='", round(xs[n], 1), "' cy='", round(ys[n], 1),
    "' r='2.5' fill='", renk, "'/></svg>"
  )
}

## ============================================================
## YARDIMCI: Renk fonksiyonlari (popup icin)
## ============================================================
risk_baslik_rengi <- function(rs) {
  r <- as.character(rs)
  if (is.na(r) || !(r %in% names(RISK_RENK))) "#34495e" else RISK_RENK[[r]]
}

renk_koyu <- function(hex, faktor = 0.75) {
  rgb <- col2rgb(hex)
  rgb_yeni <- pmax(0, round(rgb * faktor))
  sprintf("#%02X%02X%02X", rgb_yeni[1], rgb_yeni[2], rgb_yeni[3])
}

aqi_kategori <- function(pm25) {
  if (is.na(pm25)) return(list(renk = "#95a5a6", etiket = "Veri Yok"))
  if (pm25 < 12)   return(list(renk = "#27ae60", etiket = "Iyi"))
  if (pm25 < 35)   return(list(renk = "#f1c40f", etiket = "Orta"))
  if (pm25 < 55)   return(list(renk = "#e67e22", etiket = "Kotu"))
  if (pm25 < 150)  return(list(renk = "#e74c3c", etiket = "Tehlikeli"))
  return(list(renk = "#7d2424", etiket = "Cok Tehlikeli"))
}

## ============================================================
## YARDIMCI: SEHIR POPUP KARTI (ana harita)
## ============================================================
## Sadece SEHIR-spesifik metrikleri gosterir.
## Country-level (HDI/Internet/Yenilenebilir) gosterilmiyor cunku
## ayni ulkedeki tum sehirlerde ayni deger.
sehir_popup_uret <- function(df, zaman_data = NULL) {

  ## Sparkline'lar icin zaman serisi haritasi (sehir bazli)
  spark_co2   <- character(nrow(df))
  spark_gsyih <- character(nrow(df))
  spark_nufus <- character(nrow(df))

  if (!is.null(zaman_data) && nrow(zaman_data) > 0) {
    z <- zaman_data[order(zaman_data$Sehir, zaman_data$Yil), ]
    co2_map <- tapply(z$CO2,   z$Sehir,
                      function(x) sparkline_svg(x, renk = "#e74c3c", dolgu = "#e74c3c22"))
    gsy_map <- tapply(z$GSYIH, z$Sehir,
                      function(x) sparkline_svg(x, renk = "#27ae60", dolgu = "#27ae6022"))
    nuf_map <- tapply(z$Nufus, z$Sehir,
                      function(x) sparkline_svg(x, renk = "#8e44ad", dolgu = "#8e44ad22"))
    spark_co2   <- as.character(co2_map[df$Sehir]); spark_co2[is.na(spark_co2)]     <- ""
    spark_gsyih <- as.character(gsy_map[df$Sehir]); spark_gsyih[is.na(spark_gsyih)] <- ""
    spark_nufus <- as.character(nuf_map[df$Sehir]); spark_nufus[is.na(spark_nufus)] <- ""
  }

  vapply(seq_len(nrow(df)), function(i) {
    risk_renk <- risk_baslik_rengi(df$Risk_Yeni[i])
    risk_renk_koyu <- renk_koyu(risk_renk, 0.7)
    aqi <- aqi_kategori(df$PM25[i])

    sv_url <- sprintf("https://www.google.com/maps/@?api=1&map_action=pano&viewpoint=%f,%f",
                      df$Enlem[i], df$Boylam[i])

    sprintf("
<div style='width:340px;font-family:Segoe UI,Arial,sans-serif;
            border-radius:8px;overflow:hidden;background:white;
            box-shadow:0 4px 12px rgba(0,0,0,0.18);'>
  <div style='background:linear-gradient(135deg,%s,%s);color:white;padding:12px 16px;'>
    <div style='font-size:10px;text-transform:uppercase;opacity:0.85;letter-spacing:1.2px;'>
      %s &middot; %s
    </div>
    <div style='font-size:20px;font-weight:700;margin-top:2px;line-height:1.2;'>%s</div>
    <div style='margin-top:8px;display:inline-block;background:rgba(255,255,255,0.25);
                padding:3px 11px;border-radius:14px;font-size:11px;font-weight:600;'>
      &#9888; %s &middot; Risk: %.3f
    </div>
  </div>
  <div style='padding:10px;background:#f8f9fa;display:grid;
              grid-template-columns:1fr 1fr;gap:6px;'>
    <div style='background:white;padding:8px 10px;border-radius:5px;border-left:3px solid #3498db;'>
      <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;letter-spacing:0.5px;'>NUFUS</div>
      <div style='font-size:17px;font-weight:700;color:#2c3e50;'>%.1f M</div>
    </div>
    <div style='background:white;padding:8px 10px;border-radius:5px;border-left:3px solid #27ae60;'>
      <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;letter-spacing:0.5px;'>GSYIH</div>
      <div style='font-size:17px;font-weight:700;color:#2c3e50;'>$%.0f Mlr</div>
    </div>
    <div style='background:white;padding:8px 10px;border-radius:5px;border-left:3px solid #e74c3c;'>
      <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;letter-spacing:0.5px;'>CO2</div>
      <div style='font-size:17px;font-weight:700;color:#2c3e50;'>%.1f Mt</div>
    </div>
    <div style='background:white;padding:8px 10px;border-radius:5px;border-left:3px solid #16a085;'>
      <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;letter-spacing:0.5px;'>YESIL ALAN</div>
      <div style='font-size:17px;font-weight:700;color:#2c3e50;'>%.0f%%</div>
    </div>
  </div>
  <div style='padding:10px 14px;background:%s22;border-top:1px solid #ecf0f1;
              display:flex;justify-content:space-between;align-items:center;'>
    <div>
      <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;'>HAVA KALITESI</div>
      <div style='font-size:15px;font-weight:700;color:#2c3e50;'>PM2.5: %.0f &mu;g/m&sup3;</div>
    </div>
    <div style='background:%s;color:white;padding:6px 12px;border-radius:5px;
                font-size:11px;font-weight:600;'>%s</div>
  </div>
  %s
  <div style='padding:10px 14px;background:white;border-top:1px solid #ecf0f1;text-align:right;'>
    <a href='%s' target='_blank'
       style='background:#4285f4;color:white;padding:6px 12px;
              border-radius:5px;text-decoration:none;font-size:11px;font-weight:600;'>
      &#x1F6B6; Sokak Gorunumu
    </a>
  </div>
</div>
",
      risk_renk, risk_renk_koyu,
      hesc(df$Ulke[i]), hesc(df$Kita[i]),
      hesc(df$Sehir[i]),
      hesc(df$Risk_Yeni[i]), df$Risk_Skoru[i],
      df$Nufus[i], df$GSYIH[i], df$CO2[i], df$Yesil_Alan[i],
      aqi$renk,
      df$PM25[i],
      aqi$renk, hesc(aqi$etiket),
      ## Sparkline blogu (sadece sehir-spesifik trendler)
      if (nzchar(spark_co2[i])) sprintf("
        <div style='padding:10px 14px;background:#fafafa;border-top:1px solid #ecf0f1;'>
          <div style='font-size:9px;color:#7f8c8d;text-transform:uppercase;
                      letter-spacing:0.5px;margin-bottom:4px;'>TRENDLER 2010-2024</div>
          <div style='display:grid;grid-template-columns:1fr 1fr 1fr;gap:6px;font-size:10px;'>
            <div><div style='color:#7f8c8d;margin-bottom:2px;'>CO2</div>%s</div>
            <div><div style='color:#7f8c8d;margin-bottom:2px;'>GSYIH</div>%s</div>
            <div><div style='color:#7f8c8d;margin-bottom:2px;'>Nufus</div>%s</div>
          </div>
        </div>", spark_co2[i], spark_gsyih[i], spark_nufus[i]) else "",
      sv_url
    )
  }, character(1))
}

## ============================================================
## YARDIMCI: METRIK ODAKLI POPUP (sade, tek metrik vurgulu)
## ============================================================
metrik_odakli_popup <- function(df, metrik, metrik_etiket = NULL,
                                birim = "", format_fn = function(x) format(round(x, 3), big.mark = ",")) {
  if (is.null(metrik_etiket)) metrik_etiket <- metrik
  vapply(seq_len(nrow(df)), function(i) {
    deger <- df[[metrik]][i]
    risk_renk <- risk_baslik_rengi(df$Risk_Yeni[i])
    risk_koyu <- renk_koyu(risk_renk, 0.7)
    deger_str <- if (is.na(deger)) "-" else format_fn(deger)
    sprintf("
<div style='width:240px;font-family:Segoe UI,Arial;border-radius:6px;
            overflow:hidden;background:white;box-shadow:0 4px 10px rgba(0,0,0,0.18);'>
  <div style='background:linear-gradient(135deg,%s,%s);color:white;padding:10px 14px;'>
    <div style='font-size:9px;opacity:0.85;text-transform:uppercase;letter-spacing:1.2px;'>
      %s &middot; %s
    </div>
    <div style='font-size:18px;font-weight:700;margin-top:2px;line-height:1.1;'>%s</div>
  </div>
  <div style='padding:20px 14px;text-align:center;'>
    <div style='font-size:10px;color:#7f8c8d;text-transform:uppercase;
                letter-spacing:0.8px;font-weight:600;'>%s</div>
    <div style='font-size:36px;font-weight:700;color:#2c3e50;line-height:1.1;margin-top:8px;'>
      %s%s
    </div>
  </div>
</div>
",
      risk_renk, risk_koyu,
      hesc(df$Ulke[i]), hesc(df$Kita[i]),
      hesc(df$Sehir[i]),
      hesc(metrik_etiket),
      deger_str,
      if (nchar(birim) > 0) sprintf(" <span style='font-size:16px;color:#7f8c8d;'>%s</span>", birim) else ""
    )
  }, character(1))
}

## PM2.5 odakli popup (hava sekmesi)
pm25_odakli_popup <- function(df) {
  vapply(seq_len(nrow(df)), function(i) {
    aqi <- aqi_kategori(df$PM25[i])
    aqi_koyu <- renk_koyu(aqi$renk, 0.75)
    sprintf("
<div style='width:250px;font-family:Segoe UI,Arial;border-radius:6px;
            overflow:hidden;background:white;box-shadow:0 4px 10px rgba(0,0,0,0.18);'>
  <div style='background:linear-gradient(135deg,%s,%s);color:white;padding:10px 14px;'>
    <div style='font-size:9px;opacity:0.85;text-transform:uppercase;letter-spacing:1.2px;'>
      %s &middot; %s
    </div>
    <div style='font-size:18px;font-weight:700;margin-top:2px;'>%s</div>
  </div>
  <div style='padding:18px 14px;text-align:center;'>
    <div style='font-size:10px;color:#7f8c8d;text-transform:uppercase;letter-spacing:0.8px;'>
      PM2.5 HAVA KIRLILIGI
    </div>
    <div style='font-size:42px;font-weight:700;color:%s;line-height:1.1;margin:6px 0;'>%.0f</div>
    <div style='font-size:11px;color:#95a5a6;margin-bottom:10px;'>&mu;g/m&sup3;</div>
    <div style='display:inline-block;background:%s;color:white;padding:5px 14px;
                border-radius:14px;font-size:12px;font-weight:600;'>%s</div>
  </div>
</div>
",
      aqi$renk, aqi_koyu,
      hesc(df$Ulke[i]), hesc(df$Kita[i]),
      hesc(df$Sehir[i]),
      aqi$renk, df$PM25[i],
      aqi$renk, hesc(aqi$etiket)
    )
  }, character(1))
}

shinyApp(ui = ui, server = server)
