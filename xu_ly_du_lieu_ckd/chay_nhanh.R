# =============================================================================
# chay_nhanh.R — MỞ FILE NÀY, SỬA 2 DÒNG CẤU HÌNH, RỒI BẤM "Source"
#
#   CHE_DO = "thu"     : lấy ngẫu nhiên vài PDF + Excel trong thư mục data, chạy thử
#                        bước 0 và bước 1 trong thư mục riêng "chay_thu/", rồi ước tính
#                        thời gian chạy toàn bộ. Không đụng tới dữ liệu thật.
#   CHE_DO = "toan_bo" : chạy bước 0 + bước 1 trên toàn bộ thư mục data.
# =============================================================================

# ---------------------------- CẤU HÌNH ---------------------------------------
# Dán đường dẫn thư mục data vào giữa r"(  và  )" — dán nguyên kiểu Windows cũng được,
# ví dụ: r"(D:\lv\data)"  hoặc  r"("D:\lv\data")"
THU_MUC_DATA <- r"(D:\duong_dan\den\thu_muc\data)"   # sửa thành thư mục dữ liệu trên máy bạn

CHE_DO <- "toan_bo"      # "toan_bo": chạy toàn bộ dữ liệu; "thu": chạy thử trên vài chục file

SO_PDF_THU   <- 10       # số PDF lấy thử
SO_EXCEL_THEM <- 10      # số file Excel lấy thêm ngẫu nhiên
# -----------------------------------------------------------------------------

local({
  f <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
  if (is.na(f) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p) && basename(p) == "chay_nhanh.R") f <- p
  }
  if (!is.na(f)) setwd(dirname(f))
})
if (!file.exists("ham_xu_ly.R"))
  stop("Không thấy ham_xu_ly.R trong thư mục làm việc (", getwd(), ").\n",
       "Vào Session → Set Working Directory → To Source File Location rồi chạy lại.")

# ---- 1. Cài gói còn thiếu ----------------------------------------------------
goi <- c("readxl", "pdftools", "qpdf", "dplyr", "tidyr", "stringr", "stringi", "purrr",
         "readr", "lubridate", "tibble", "writexl", "rstudioapi")
# Kiểm tra mà KHÔNG nạp gói (nạp rồi thì Windows khóa file, không cập nhật được)
da_cai <- function(p) nzchar(system.file(package = p))
thieu <- goi[!vapply(goi, da_cai, logical(1))]
if (!da_cai("rlang") || packageVersion("rlang") < "1.1.7") thieu <- union(thieu, "rlang")
if (length(thieu)) {
  if (any(c("rlang", "vctrs", "cli") %in% loadedNamespaces()))
    stop("Phiên R này đang nạp sẵn gói cũ nên không cập nhật được.\n",
         "Vào Session → Restart R (Ctrl + Shift + F10), rồi bấm Source lại ngay.")
  message("Cài các gói còn thiếu hoặc quá cũ: ", paste(thieu, collapse = ", "))
  unlink(file.path(.libPaths()[1], "00LOCK"), recursive = TRUE)   # khóa sót lại từ lần cài lỗi trước
  if (.Platform$OS.type == "windows") install.packages(thieu, type = "binary") else install.packages(thieu)
}
loi_nap <- Filter(Negate(is.null), lapply(goi[goi != "rstudioapi"], function(p)
  tryCatch({ loadNamespace(p); NULL }, error = function(e) paste0(p, ": ", conditionMessage(e)))))
if (length(loi_nap))
  stop("Chưa nạp được gói:\n", paste(loi_nap, collapse = "\n"),
       "\n\nVào Session → Restart R, chạy install.packages(\"rlang\") trong Console, rồi Source lại.")

# ---- 2. Kiểm tra thư mục data ------------------------------------------------
THU_MUC_DATA <- gsub("\\\\", "/", gsub('^\\s*"|"\\s*$', "", THU_MUC_DATA))
if (!dir.exists(THU_MUC_DATA))
  stop("Không tìm thấy thư mục: ", THU_MUC_DATA, "\nKiểm tra lại dòng THU_MUC_DATA ở đầu file.")

message("Đang liệt kê file trong ", THU_MUC_DATA, " ...")
tat_ca <- list.files(THU_MUC_DATA, recursive = TRUE, full.names = TRUE)
if (!length(tat_ca)) stop("Thư mục data rỗng.")
duoi <- tolower(tools::file_ext(tat_ca)); duoi[duoi == ""] <- "(không đuôi)"
kich_thuoc <- file.size(tat_ca) / 1024^2
thong_ke <- aggregate(list(so_file = rep(1L, length(duoi)), dung_luong_MB = kich_thuoc),
                      by = list(duoi = duoi), FUN = sum)
thong_ke <- thong_ke[order(-thong_ke$so_file), ]
thong_ke$dung_luong_MB <- round(thong_ke$dung_luong_MB, 1)
cat("\n===== THỐNG KÊ THƯ MỤC DATA =====\n")
cat("Tổng:", length(tat_ca), "file,", round(sum(kich_thuoc) / 1024, 2), "GB\n")
print(thong_ke, row.names = FALSE)
cat("\n")

# ---- 3. Nạp các hàm --------------------------------------------------------------
options(ckd.chi_nap_ham = TRUE, ckd.giu_thu_muc = TRUE)
tryCatch({
  source("sap_xep_file.R", encoding = "UTF-8")
  source("chay_pipeline.R", encoding = "UTF-8")
}, finally = options(ckd.chi_nap_ham = NULL, ckd.giu_thu_muc = NULL))

mo_thu_muc <- function(d) if (.Platform$OS.type == "windows") try(shell.exec(normalizePath(d)), silent = TRUE)
phut <- function(t) as.numeric(t, units = "mins")
in_tg <- function(m) if (m < 1) paste(max(1, round(m * 60)), "giây") else paste(round(m, 1), "phút")

if (CHE_DO == "thu") {
  # ---- 4a. Chọn mẫu thử ----
  la_pdf <- duoi == "pdf"; la_xls <- duoi %in% c("xlsx", "xls", "csv")
  set.seed(2026)
  pdf_ds <- tat_ca[la_pdf]
  pdf_chon <- if (length(pdf_ds) > SO_PDF_THU) sample(pdf_ds, SO_PDF_THU) else pdf_ds
  ma_chon <- unique(na.omit(stringr::str_extract(basename(pdf_chon), "\\d{6,}")))
  xls_ds <- tat_ca[la_xls]
  xls_khop <- xls_ds[stringr::str_extract(basename(xls_ds), "\\d{6,}") %in% ma_chon]
  con_lai <- setdiff(xls_ds, xls_khop)
  xls_them <- if (length(con_lai) > SO_EXCEL_THEM) sample(con_lai, SO_EXCEL_THEM) else con_lai
  mau <- c(pdf_chon, xls_khop, xls_them)
  if (!length(mau)) {
    # không có PDF/Excel nhận theo đuôi (có thể còn file nén hoặc file không đuôi): lấy ngẫu nhiên
    mau <- sample(tat_ca, min(20, length(tat_ca)))
  }
  unlink("chay_thu", recursive = TRUE)
  dir.create("chay_thu/nguon", recursive = TRUE)
  file.copy(mau, file.path("chay_thu/nguon", sprintf("%03d_%s", seq_along(mau), basename(mau))))
  mb_pdf_mau <- sum(file.size(mau[tolower(tools::file_ext(mau)) == "pdf"])) / 1024^2
  cat("Chạy thử với", length(mau), "file:", length(pdf_chon), "PDF,",
      length(xls_khop), "Excel cùng mã với PDF đã chọn,", length(xls_them), "Excel ngẫu nhiên\n\n")

  # ---- 5a. Bước 0 + bước 1 trên mẫu thử ----
  SAP_XEP$nguon <- "chay_thu/nguon"; SAP_XEP$dich <- "chay_thu/du_lieu_goc"
  SAP_XEP$thu_muc_khoa <- "chay_thu/khoa"; SAP_XEP$ghi_de <- TRUE
  t0 <- Sys.time(); sap_xep(SAP_XEP); t1 <- Sys.time()
  CAU_HINH$thu_muc_xet_nghiem <- "chay_thu/du_lieu_goc/xet_nghiem"
  CAU_HINH$thu_muc_benh_an <- "chay_thu/du_lieu_goc/benh_an"
  CAU_HINH$thu_muc_dau_ra <- "chay_thu/ket_qua"; CAU_HINH$thu_muc_khoa <- "chay_thu/khoa"
  chay_pipeline(CAU_HINH); t2 <- Sys.time()

  # ---- 6a. Ước tính thời gian chạy toàn bộ ----
  mb_pdf_tong <- sum(kich_thuoc[la_pdf])
  he_so <- if (mb_pdf_mau > 0) mb_pdf_tong / mb_pdf_mau else length(tat_ca) / length(mau)
  cat("\n===== KẾT QUẢ CHẠY THỬ =====\n")
  cat("Bước 0 mất", in_tg(phut(t1 - t0)), "; bước 1 mất", in_tg(phut(t2 - t1)), "\n")
  cat("Ước tính chạy toàn bộ: bước 0 khoảng", in_tg(phut(t1 - t0) * he_so),
      ", bước 1 khoảng", in_tg(phut(t2 - t1) * he_so), "\n")
  cat("Kết quả thử nằm trong thư mục:", normalizePath("chay_thu"), "\n")
  cat("Mở chay_thu/ket_qua/tat_ca_bang.xlsx để xem. Nếu ổn, đổi CHE_DO <- \"toan_bo\" rồi Source lại.\n")
  mo_thu_muc("chay_thu/ket_qua")

} else if (CHE_DO == "toan_bo") {
  SAP_XEP$nguon <- THU_MUC_DATA; SAP_XEP$ghi_de <- TRUE
  # ghi lại cảnh báo (đã che chữ số và nội dung trong ngoặc) để đưa vào báo cáo
  canh_bao <- character()
  bat_cb <- function(w) {
    m <- gsub("\033\\[[0-9;]*m", "", conditionMessage(w))          # bỏ mã màu của cli
    m <- gsub("\\d", "#", gsub("'[^']*'|\"[^\"]*\"|‘[^’]*’|`[^`]*`", "'…'", m))
    canh_bao <<- c(canh_bao, substr(gsub("\\s+", " ", m), 1, 160))
  }
  withCallingHandlers({
    t0 <- Sys.time(); sap_xep(SAP_XEP); t1 <- Sys.time()
    chay_pipeline(CAU_HINH); t2 <- Sys.time()
  }, warning = bat_cb)
  cat("\n===== XONG =====\n")
  cat("Bước 0 mất", in_tg(phut(t1 - t0)), "; bước 1 mất", in_tg(phut(t2 - t1)), "\n")
  cat("Kết quả đã ẩn danh:", normalizePath(CAU_HINH$thu_muc_dau_ra), "\n")
  # Chẩn đoán nhanh (bỏ qua phần đọc lại PDF) và mở file chan_doan.txt
  cat("\nĐang tạo báo cáo chẩn đoán (chỉ có số đếm) ...\n")
  options(ckd.chan_doan_nhanh = TRUE, ckd.che_do_chan_doan = "toan_bo")
  ok <- tryCatch({ capture.output(source("chan_doan_loi.R", encoding = "UTF-8")); TRUE },
                 error = function(e) { message("Không tạo được báo cáo chẩn đoán: ", conditionMessage(e)); FALSE })
  options(ckd.chan_doan_nhanh = NULL, ckd.che_do_chan_doan = NULL)
  # Bước 2: phân tích thống kê
  ok_pt <- FALSE
  if (file.exists("phan_tich.R")) {
    cat("\n===== BƯỚC 2: PHÂN TÍCH =====\n")
    options(ckd.trong_chay_nhanh = TRUE)
    ok_pt <- tryCatch({ source("phan_tich.R", encoding = "UTF-8"); TRUE },
                      error = function(e) { message("Phân tích bị lỗi: ", conditionMessage(e)); FALSE },
                      finally = options(ckd.trong_chay_nhanh = NULL))
  }
  # gộp hai báo cáo (chỉ có số tổng hợp) thành một file để gửi
  dem_cb <- if (length(canh_bao)) sort(table(canh_bao), decreasing = TRUE) else NULL
  gop <- c("==================== CẢNH BÁO KHI CHẠY BƯỚC 0–1 (đã che số) ====================",
           if (length(dem_cb)) paste0("  [", as.integer(dem_cb), " lần] ", names(dem_cb)) else "  (không có)", "",
           if (ok) readLines("chan_doan.txt", encoding = "UTF-8"),
           if (ok_pt) c("", readLines("ket_qua_phan_tich/tom_tat_phan_tich.txt", encoding = "UTF-8")))
  if (length(gop)) {
    writeLines(gop, "gui_cho_claude.txt", useBytes = FALSE)
    f_g <- normalizePath("gui_cho_claude.txt")
    cat("\n>>> GỬI CHO CLAUDE file:", f_g, "\n    (Notepad sẽ tự mở: Ctrl+A, Ctrl+C rồi dán vào chat — chỉ có số tổng hợp)\n")
    if (ok_pt) cat("    Bảng và hình cho luận văn: ", normalizePath("ket_qua_phan_tich"), "\n")
    if (.Platform$OS.type == "windows") shell.exec(f_g)
  }
} else stop('CHE_DO phải là "thu" hoặc "toan_bo".')
