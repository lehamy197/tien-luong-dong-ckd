# =============================================================================
# sap_xep_file.R - BƯỚC 0: SẮP XẾP DỮ LIỆU GỐC ĐANG LỘN XỘN
#
# Chạy MỘT LẦN trước chay_pipeline.R. Script này:
#   1. Tìm mọi file trong thư mục nguồn (kể cả thư mục con), giải nén .zip
#      (và .rar/.7z nếu máy có 7-Zip), kể cả file nén lồng trong file nén.
#   2. Nhận loại file theo NỘI DUNG (không tin tên hay đuôi file).
#   3. Bỏ file trùng (cùng nội dung).
#   4. PDF: đọc mã bệnh nhân trên từng trang, tách PDF gộp nhiều bệnh nhân
#      và gộp các PDF của cùng một bệnh nhân -> benh_an/<mã BN>.pdf
#   5. Excel: tìm từng bảng xét nghiệm (mỗi sheet, mỗi khối), xác định mã bệnh nhân
#      từ nhãn trong bảng / mã bệnh phẩm trên phiếu PDF / tên sheet / tên file
#      -> xet_nghiem/<mã BN>__....xlsx
#   6. File không xác định được bệnh nhân -> chua_xac_dinh/ để xem bằng tay.
# File gốc KHÔNG bị sửa, xóa hay di chuyển.
# =============================================================================

# Đặt thư mục làm việc là thư mục chứa file này (khi bấm Source hoặc gọi source())
if (!isTRUE(getOption("ckd.giu_thu_muc"))) local({
  f <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
  if (is.na(f) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p) && basename(p) == "sap_xep_file.R") f <- p
  }
  if (!is.na(f)) setwd(dirname(f))
})

# ---------------------------- CẤU HÌNH ---------------------------------------
SAP_XEP <- list(
  # Thư mục (hoặc MỘT file .zip/.rar/.7z/.pdf/.xlsx) chứa toàn bộ dữ liệu lộn xộn
  nguon = "du_lieu_lon_xon",
  # Nơi ghi dữ liệu đã sắp xếp (chay_pipeline.R đọc từ đây)
  dich  = "du_lieu_goc",
  # Danh mục file có mã bệnh nhân thật: KHÔNG chia sẻ
  thu_muc_khoa = "khoa_lien_ket_KHONG_CHIA_SE",
  # Đường dẫn 7-Zip để giải nén .rar/.7z (để NA thì tự tìm)
  duong_dan_7z = NA,
  do_sau_giai_nen_toi_da = 6,
  ghi_de = FALSE,                 # TRUE: xóa kết quả sắp xếp cũ trong `dich` rồi làm lại
  giu_thu_muc_giai_nen = FALSE
)
# -----------------------------------------------------------------------------

source("ham_xu_ly.R", encoding = "UTF-8")

# ---- Tiện ích ---------------------------------------------------------------

tim_7z <- function(goi_y) {
  ung <- c(goi_y, Sys.which("7z"), Sys.which("7za"),
           "C:/Program Files/7-Zip/7z.exe", "C:/Program Files (x86)/7-Zip/7z.exe",
           "/usr/bin/7z", "/opt/homebrew/bin/7z", "/usr/local/bin/7z")
  ung <- ung[!is.na(ung) & nzchar(ung)]
  ung <- ung[file.exists(ung)]
  if (length(ung)) ung[1] else NA_character_
}

nhan_loai_file <- function(f) {
  sz <- file.size(f)
  if (is.na(sz) || sz == 0) return("rong")
  b <- readBin(f, "raw", 8)
  hex <- paste(sprintf("%02x", as.integer(b)), collapse = "")
  if (startsWith(hex, "25504446")) return("pdf")
  if (startsWith(hex, "504b0304")) {
    ten <- tryCatch(utils::unzip(f, list = TRUE)$Name, error = function(e) character())
    if (any(ten == "xl/workbook.xml")) return("xlsx")
    if (any(startsWith(ten, "word/"))) return("docx")
    return("zip")
  }
  if (startsWith(hex, "d0cf11e0a1b11ae1")) {
    tmp <- tempfile(fileext = ".xls"); file.copy(f, tmp)
    ok <- !inherits(try(readxl::excel_sheets(tmp), silent = TRUE), "try-error")
    unlink(tmp)
    return(if (ok) "xls" else "office_cu_khac")
  }
  if (startsWith(hex, "52617221")) return("rar")
  if (startsWith(hex, "377abcaf271c")) return("7z")
  if (startsWith(hex, "ffd8ff") || startsWith(hex, "89504e47") ||
      startsWith(hex, "49492a00") || startsWith(hex, "4d4d002a")) return("anh")
  ext <- tolower(tools::file_ext(f))
  if (ext %in% c("csv", "txt")) return("csv")
  "khac"
}

trich_dan <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")

giai_nen <- function(f, loai, exdir, z7) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  co_file <- function() length(list.files(exdir, recursive = TRUE, all.files = TRUE, no.. = TRUE)) > 0
  if (loai == "zip") {
    r <- try(suppressWarnings(utils::unzip(f, exdir = exdir)), silent = TRUE)
    if (!inherits(r, "try-error") && co_file()) return(TRUE)
  }
  if (!is.na(z7)) {
    suppressWarnings(system2(z7, c("x", "-y", paste0("-o", trich_dan(exdir)), trich_dan(f)),
                             stdout = FALSE, stderr = FALSE))
    return(co_file())
  }
  FALSE
}

ma_bam <- function(f) unname(tools::md5sum(f))

# ---- Chạy ---------------------------------------------------------------------

sap_xep <- function(CH) {
  nguon <- normalizePath(CH$nguon, mustWork = TRUE)
  dich <- CH$dich
  dir.create(dich, showWarnings = FALSE, recursive = TRUE)
  dich <- normalizePath(dich)
  tm <- list(xn = file.path(dich, "xet_nghiem"), ba = file.path(dich, "benh_an"),
             cxd = file.path(dich, "chua_xac_dinh"), tam = file.path(dich, "_giai_nen"))
  da_co <- any(map_lgl(tm[c("xn", "ba", "cxd")], ~ dir.exists(.x) && length(list.files(.x, recursive = TRUE)) > 0))
  if (da_co && !CH$ghi_de)
    stop("Thư mục '", dich, "' đã có kết quả sắp xếp. Đặt ghi_de = TRUE để làm lại, hoặc đổi `dich`.")
  if (CH$ghi_de) for (d in tm) unlink(d, recursive = TRUE)
  for (d in tm) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  dir.create(CH$thu_muc_khoa, showWarnings = FALSE, recursive = TRUE)
  z7 <- tim_7z(CH$duong_dan_7z)
  message("7-Zip: ", if (is.na(z7)) "không tìm thấy (chỉ giải nén được .zip)" else z7)

  # ---- 1. Liệt kê và giải nén ----
  message("[1/5] Liệt kê và giải nén ...")
  ra_ngoai <- function(p) !any(startsWith(normalizePath(p, mustWork = FALSE), unlist(tm)))
  goc <- if (dir.exists(nguon)) list.files(nguon, recursive = TRUE, full.names = TRUE) else nguon
  goc <- goc[map_lgl(goc, ra_ngoai)]
  if (!length(goc)) stop("Không tìm thấy file nào trong '", nguon, "'. Hãy chép dữ liệu gốc vào đó rồi chạy lại.")
  hien_thi <- if (dir.exists(nguon)) substring(normalizePath(goc), nchar(nguon) + 2) else basename(goc)
  hang_doi <- tibble(duong_dan = goc, nguon_hien_thi = hien_thi, do_sau = 0L)
  ds <- list(); k_nen <- 0L
  while (nrow(hang_doi)) {
    h <- hang_doi[1, ]; hang_doi <- hang_doi[-1, ]
    loai <- nhan_loai_file(h$duong_dan)
    dong <- tibble(duong_dan = h$duong_dan, nguon = h$nguon_hien_thi, loai = loai,
                   kich_thuoc_kb = round(file.size(h$duong_dan) / 1024, 1), van_de = NA_character_)
    if (loai %in% c("zip", "rar", "7z")) {
      if (h$do_sau >= CH$do_sau_giai_nen_toi_da) {
        dong$van_de <- "file_nen_long_qua_sau"
      } else {
        k_nen <- k_nen + 1L
        exdir <- file.path(tm$tam, sprintf("%05d", k_nen))
        if (giai_nen(h$duong_dan, loai, exdir, z7)) {
          con <- list.files(exdir, recursive = TRUE, full.names = TRUE)
          hang_doi <- bind_rows(hang_doi, tibble(
            duong_dan = con, nguon_hien_thi = paste0(h$nguon_hien_thi, " > ", substring(con, nchar(exdir) + 2)),
            do_sau = h$do_sau + 1L))
          dong$van_de <- paste0("da_giai_nen_", length(con), "_file")
        } else {
          dong$van_de <- if (loai == "zip") "khong_giai_nen_duoc" else "can_7zip_de_giai_nen"
        }
      }
    }
    ds[[length(ds) + 1]] <- dong
  }
  dm <- bind_rows(ds) %>% mutate(stt = row_number(), ma_bam = NA_character_, trung_voi = NA_character_,
                                 so_trang = NA_integer_, so_bang_xn = NA_integer_,
                                 ma_bn = NA_character_, dich = NA_character_)
  du_lieu <- dm$loai %in% c("pdf", "xlsx", "xls", "csv")
  dm$ma_bam[du_lieu] <- ma_bam(dm$duong_dan[du_lieu])
  trung <- du_lieu & duplicated(dm$ma_bam) & !is.na(dm$ma_bam)
  dm$trung_voi[trung] <- dm$nguon[match(dm$ma_bam[trung], dm$ma_bam)]
  dm$van_de[trung] <- "trung_noi_dung_bo_qua"
  message("      ", nrow(dm), " file; ", sum(dm$loai == "pdf"), " PDF, ",
          sum(dm$loai %in% c("xlsx", "xls", "csv")), " bảng tính, ", sum(trung), " file trùng")

  them_van_de <- function(i, v) dm$van_de[i] <<- ifelse(is.na(dm$van_de[i]), v, paste(dm$van_de[i], v, sep = ";"))
  chep_cxd <- function(i, nhom) {
    d <- file.path(tm$cxd, nhom); dir.create(d, showWarnings = FALSE, recursive = TRUE)
    ra <- file.path(d, sprintf("%05d_%s", dm$stt[i], basename(dm$duong_dan[i])))
    file.copy(dm$duong_dan[i], ra, overwrite = TRUE)
    dm$dich[i] <<- substring(ra, nchar(dich) + 2)
  }

  # ---- 2. PDF: mã bệnh nhân theo trang ----
  message("[2/5] Đọc mã bệnh nhân trên từng trang PDF ...")
  trang <- list()
  ds_pdf <- which(dm$loai == "pdf" & !trung)
  for (n in seq_along(ds_pdf)) {
    i <- ds_pdf[n]
    if (n %% 100 == 0) message("      ... ", n, "/", length(ds_pdf))
    pages <- tryCatch(stri_trans_nfc(pdf_text(dm$duong_dan[i])), error = function(e) NULL)
    if (is.null(pages)) { them_van_de(i, "pdf_loi_khong_doc_duoc"); chep_cxd(i, "pdf_loi"); next }
    dm$so_trang[i] <- length(pages)
    if (sum(nchar(str_trim(pages))) < 30 * length(pages)) {
      them_van_de(i, "pdf_la_anh_scan_can_ocr"); chep_cxd(i, "pdf_scan"); next
    }
    loai_trang <- map_chr(pages, nhan_dien_loai_trang)
    tr <- tibble(stt = dm$stt[i], trang = seq_along(pages),
                 id_in = str_match(pages, MAU_MA_BN)[, 2], ma_ba = str_match(pages, MAU_MA_BA)[, 2],
                 ma_file = str_extract(basename(dm$duong_dan[i]), "\\d{6,}"),
                 la_dau_phieu = !is.na(loai_trang), bam = map_chr(pages, rlang::hash),
                 ma_bp = str_match(pages, "Mã BP:\\s*(\\d{6}-\\d+)")[, 2])
    trang[[length(trang) + 1]] <- tr
  }
  trang <- bind_rows(trang)
  if (!nrow(trang)) trang <- tibble(stt = integer(), trang = integer(), id_in = character(), ma_ba = character(),
                                   ma_file = character(), la_dau_phieu = logical(), bam = character(), ma_bp = character())
  # Gán mã bệnh nhân: học mã bệnh án -> mã bệnh nhân trên TOÀN BỘ dữ liệu, rồi điền từng file
  ban_do_ba <- ban_do_ma_ba(trang$id_in, trang$ma_ba)
  trang <- trang %>% group_by(stt) %>% group_modify(function(d, k) {
    g <- dien_ma_trang(d$id_in, d$ma_ba, ban_do_ba, d$ma_file[1])
    mutate(d, ma_bn = g$id, in_ma = g$in_ma, nguon_ma = g$nguon)
  }) %>% ungroup()
  for (i in ds_pdf) {
    tr <- trang[trang$stt == dm$stt[i], ]
    if (!nrow(tr)) next
    mf <- tr$ma_file[1]
    if (!is.na(mf) && any(tr$in_ma) && !mf %in% tr$id_in) them_van_de(i, "ten_file_khac_ma_trong_noi_dung")
    for (ng in c("qua_ma_benh_an", "trang_sau", "ten_file")) {
      k <- sum(tr$nguon_ma %in% ng)
      if (k) them_van_de(i, paste0(k, "_trang_gan_ma_", ng))
    }
    n_dau_khong_ma <- sum(tr$la_dau_phieu & !tr$in_ma & tr$nguon_ma %in% "trang_truoc")
    if (n_dau_khong_ma) them_van_de(i, paste0(n_dau_khong_ma, "_phieu_khong_in_ma_gan_theo_trang_truoc"))
    n_bn <- n_distinct(tr$ma_bn, na.rm = TRUE)
    if (n_bn > 1) them_van_de(i, paste0("pdf_gop_", n_bn, "_benh_nhan_da_tach"))
    if (any(is.na(tr$ma_bn))) them_van_de(i, paste0(sum(is.na(tr$ma_bn)), "_trang_khong_ro_ma"))
    dm$ma_bn[i] <- paste(unique(na.omit(tr$ma_bn)), collapse = ";")
  }

  # ---- 3. Ghi PDF theo bệnh nhân ----
  message("[3/5] Ghi PDF theo bệnh nhân ...")
  trang <- trang %>% group_by(ma_bn) %>% mutate(trang_trung = !is.na(ma_bn) & duplicated(bam)) %>% ungroup()
  cat_ghep <- function(tr, ra) {
    nguon_f <- dm$duong_dan[match(unique(tr$stt), dm$stt)]
    tam <- map_chr(seq_along(nguon_f), function(j) {
      s <- unique(tr$stt)[j]
      pg <- tr$trang[tr$stt == s]
      tf <- tempfile(fileext = ".pdf")
      pdftools::pdf_subset(nguon_f[j], pages = pg, output = tf)
      tf
    })
    if (length(tam) == 1) file.copy(tam, ra, overwrite = TRUE) else qpdf::pdf_combine(tam, output = ra)
    unlink(tam)
  }
  ds_bn_pdf <- sort(unique(na.omit(trang$ma_bn)))
  for (n in seq_along(ds_bn_pdf)) {
    id <- ds_bn_pdf[n]
    if (n %% 200 == 0) message("      ... ", n, "/", length(ds_bn_pdf))
    tr <- trang %>% filter(ma_bn == id, !trang_trung) %>% arrange(stt, trang)
    ra <- file.path(tm$ba, paste0(id, ".pdf"))
    nguyen_file <- n_distinct(tr$stt) == 1 && nrow(tr) == dm$so_trang[dm$stt == tr$stt[1]]
    if (nguyen_file) file.copy(dm$duong_dan[dm$stt == tr$stt[1]], ra, overwrite = TRUE) else cat_ghep(tr, ra)
  }
  khong_ma <- trang %>% filter(is.na(ma_bn))
  for (s in unique(khong_ma$stt)) {
    d <- file.path(tm$cxd, "pdf_trang_khong_ro_ma"); dir.create(d, showWarnings = FALSE)
    cat_ghep(filter(khong_ma, stt == s), file.path(d, sprintf("%05d_trang_khong_ro_ma.pdf", s)))
  }
  for (i in ds_pdf) if (is.na(dm$dich[i]) && nzchar(coalesce(dm$ma_bn[i], "")))
    dm$dich[i] <- paste(paste0("benh_an/", str_split(dm$ma_bn[i], ";")[[1]], ".pdf"), collapse = ";")

  # ---- 4. Bảng tính xét nghiệm ----
  message("[4/5] Tách bảng xét nghiệm theo bệnh nhân ...")
  bp_bn <- trang %>% filter(!is.na(ma_bp), !is.na(ma_bn)) %>% distinct(ma_bp, ma_bn)
  ds_lis_mo_ta <- list(); ds_lis_nk <- list()
  ds_xls <- which(dm$loai %in% c("xlsx", "xls", "csv") & !trung)
  for (n in seq_along(ds_xls)) {
    i <- ds_xls[n]
    if (n %% 200 == 0) message("      ... ", n, "/", length(ds_xls))
    f <- dm$duong_dan[i]; ten_goc <- basename(f)
    tf <- tempfile(fileext = if (dm$loai[i] == "xls") ".xls" else ".xlsx")
    if (dm$loai[i] == "csv") {
      x <- tryCatch(read_csv(f, col_names = FALSE, col_types = cols(.default = "c"), show_col_types = FALSE),
                    error = function(e) NULL)
      if (is.null(x)) { them_van_de(i, "csv_loi"); chep_cxd(i, "bang_tinh_loi"); next }
      writexl::write_xlsx(x, tf, col_names = FALSE)
    } else file.copy(f, tf)
    lis <- tryCatch(doc_bang_lis(tf), error = function(e) NULL)
    if (length(lis)) {                  # file xuất từ hệ thống xét nghiệm: tách theo bệnh nhân về dạng chuẩn
      unlink(tf)
      dich_ghi <- character()
      for (kk in seq_along(lis)) {
        L <- lis[[kk]]
        ds_lis_mo_ta[[length(ds_lis_mo_ta) + 1]] <- mutate(L$mo_ta, stt = dm$stt[i], .before = 1)
        ds_lis_nk[[length(ds_lis_nk) + 1]] <- L$nhan_khau
        for (id in unique(L$du_lieu$ma_bn)) {
          rong <- L$du_lieu %>% filter(ma_bn == id) %>% distinct(ma_bp, ten_goc, .keep_all = TRUE) %>%
            select(`Tên xét nghiệm` = ten_goc, ma_bp, ket_qua_goc) %>%
            pivot_wider(names_from = ma_bp, values_from = ket_qua_goc)
          ra <- file.path(tm$xn, sprintf("%s__%05d_lis%d.xlsx", id, dm$stt[i], kk))
          writexl::write_xlsx(rong, ra)
          dich_ghi <- c(dich_ghi, substring(ra, nchar(dich) + 2))
        }
        them_van_de(i, paste0("doc_kieu_he_thong_xn_", L$kieu, "_", n_distinct(L$du_lieu$ma_bn), "_benh_nhan"))
      }
      dm$so_bang_xn[i] <- length(lis)
      dm$ma_bn[i] <- paste(unique(unlist(map(lis, ~ unique(.x$du_lieu$ma_bn)))), collapse = ";")
      dm$dich[i] <- if (length(dich_ghi) > 20) paste0(length(dich_ghi), " file trong xet_nghiem/") else paste(dich_ghi, collapse = ";")
      next
    }
    khoi <- tryCatch(doc_khoi_xet_nghiem(tf, ten_file = ten_goc), error = function(e) NULL)
    unlink(tf)
    if (is.null(khoi)) { them_van_de(i, "bang_tinh_loi_khong_doc_duoc"); chep_cxd(i, "bang_tinh_loi"); next }
    if (!length(khoi)) { them_van_de(i, "khong_thay_bang_co_ma_benh_pham"); chep_cxd(i, "bang_tinh_khong_phai_xet_nghiem"); next }
    dm$so_bang_xn[i] <- length(khoi)
    ma_ghi <- character(); dich_ghi <- character()
    for (kk in seq_along(khoi)) {
      k <- khoi[[kk]]
      tu_bp <- k$du_lieu %>% distinct(ma_bp) %>% inner_join(bp_bn, by = "ma_bp") %>% count(ma_bn, sort = TRUE)
      ma_bp_bn <- if (nrow(tu_bp)) tu_bp$ma_bn[1] else NA_character_
      if (nrow(tu_bp) > 1) them_van_de(i, "ma_benh_pham_thuoc_nhieu_benh_nhan")
      id <- coalesce(k$ma_nhan, ma_bp_bn, k$ma_sheet, k$ma_file)
      ung <- unique(na.omit(c(k$ma_nhan, ma_bp_bn, k$ma_sheet, k$ma_file)))
      if (length(ung) > 1) them_van_de(i, paste0("ma_khong_khop_giua_cac_nguon(", paste(ung, collapse = "/"), ")_chon_", id))
      dl <- k$du_lieu %>% filter(!is.na(ten_goc), ten_goc != "")
      # cột mã bệnh phẩm trùng trong cùng khối -> tách thành file riêng
      dl <- dl %>% group_by(hang, ma_bp) %>% mutate(lan = row_number()) %>% ungroup()
      for (l in sort(unique(dl$lan))) {
        rong <- dl %>% filter(lan == l) %>% select(hang, `Tên xét nghiệm` = ten_goc, ma_bp, ket_qua_goc) %>%
          pivot_wider(names_from = ma_bp, values_from = ket_qua_goc) %>% arrange(hang) %>% select(-hang)
        hau_to <- sprintf("__%05d_%d%s", dm$stt[i], kk, if (l > 1) paste0("_", l) else "")
        if (is.na(id)) {
          d <- file.path(tm$cxd, "xet_nghiem_khong_ro_ma"); dir.create(d, showWarnings = FALSE)
          ra <- file.path(d, paste0("khong_ro", hau_to, ".xlsx"))
        } else ra <- file.path(tm$xn, paste0(id, hau_to, ".xlsx"))
        writexl::write_xlsx(rong, ra)
        dich_ghi <- c(dich_ghi, substring(ra, nchar(dich) + 2))
      }
      if (is.na(id)) them_van_de(i, "co_bang_khong_ro_ma_benh_nhan") else ma_ghi <- c(ma_ghi, id)
    }
    dm$ma_bn[i] <- paste(unique(ma_ghi), collapse = ";")
    dm$dich[i] <- paste(dich_ghi, collapse = ";")
  }

  if (length(ds_lis_nk)) {
    ghi_csv(bind_rows(ds_lis_nk) %>% distinct(), file.path(tm$xn, "_nhan_khau_he_thong_xn.csv"))
    ghi_csv(bind_rows(ds_lis_mo_ta), file.path(CH$thu_muc_khoa, "cach_doc_file_he_thong_xn.csv"))
  }

  # ---- 5. File khác ----
  khac <- which(!dm$loai %in% c("pdf", "xlsx", "xls", "csv", "zip", "rar", "7z") & !trung)
  for (i in khac) { them_van_de(i, paste0("khong_phai_du_lieu_(", dm$loai[i], ")")); chep_cxd(i, "khac") }
  nen_loi <- which(dm$loai %in% c("zip", "rar", "7z") & !str_detect(coalesce(dm$van_de, ""), "^da_giai_nen"))
  for (i in nen_loi) chep_cxd(i, "file_nen_chua_giai_nen")

  # ---- Báo cáo ----
  message("[5/5] Ghi danh mục và tóm tắt ...")
  bn_pdf <- ds_bn_pdf
  bn_xn <- unique(str_extract(list.files(tm$xn, pattern = "\\.xlsx$"), "^\\d{6,}"))
  doi_chieu <- tibble(ma_bn = sort(union(bn_pdf, bn_xn))) %>%
    mutate(co_benh_an = ma_bn %in% bn_pdf, co_xet_nghiem = ma_bn %in% bn_xn,
           so_trang_pdf = map_int(ma_bn, ~ sum(trang$ma_bn %in% .x & !trang$trang_trung)),
           so_file_xet_nghiem = map_int(ma_bn, ~ sum(startsWith(list.files(tm$xn), paste0(.x, "__")))))
  dm_ra <- dm %>% select(stt, nguon, loai, kich_thuoc_kb, trung_voi, so_trang, so_bang_xn, ma_bn, dich, van_de)
  ghi_csv(dm_ra, file.path(CH$thu_muc_khoa, "danh_muc_file.csv"))
  ghi_csv(doi_chieu, file.path(CH$thu_muc_khoa, "doi_chieu_benh_nhan.csv"))
  tom_tat <- tibble(
    chi_tieu = c("Tổng số file tìm thấy (kể cả trong file nén)", "File nén đã giải nén", "File nén không giải nén được",
                 "File trùng nội dung (bỏ qua)", "File PDF", "... PDF gộp nhiều bệnh nhân (đã tách)", "... PDF ảnh scan (cần OCR)",
                 "Trang PDF không rõ mã bệnh nhân", "Trang PDF trùng (bỏ qua)", "File bảng tính", "Bảng xét nghiệm tìm thấy",
                 "Bảng xét nghiệm không rõ mã bệnh nhân", "File không phải dữ liệu", "Số bệnh nhân có bệnh án",
                 "Số bệnh nhân có xét nghiệm", "Số bệnh nhân có cả hai", "Chỉ có bệnh án", "Chỉ có xét nghiệm"),
    so_luong = c(nrow(dm), sum(str_detect(coalesce(dm$van_de, ""), "^da_giai_nen")), length(nen_loi), sum(trung),
                 sum(dm$loai == "pdf"), sum(str_detect(coalesce(dm$van_de, ""), "pdf_gop_")),
                 sum(str_detect(coalesce(dm$van_de, ""), "pdf_la_anh_scan")), sum(is.na(trang$ma_bn)),
                 sum(trang$trang_trung), sum(dm$loai %in% c("xlsx", "xls", "csv")), sum(dm$so_bang_xn, na.rm = TRUE),
                 length(list.files(file.path(tm$cxd, "xet_nghiem_khong_ro_ma"))), length(khac), length(bn_pdf),
                 length(bn_xn), sum(doi_chieu$co_benh_an & doi_chieu$co_xet_nghiem),
                 sum(doi_chieu$co_benh_an & !doi_chieu$co_xet_nghiem), sum(!doi_chieu$co_benh_an & doi_chieu$co_xet_nghiem)))
  ghi_csv(tom_tat, file.path(dich, "tom_tat_sap_xep.csv"))
  if (!CH$giu_thu_muc_giai_nen) unlink(tm$tam, recursive = TRUE)
  message("Xong. Dữ liệu đã sắp xếp ở: ", dich)
  print(tom_tat, n = Inf)
  invisible(list(danh_muc = dm_ra, doi_chieu = doi_chieu, tom_tat = tom_tat))
}

# chay_nhanh.R đặt tùy chọn này để chỉ nạp hàm, rồi tự gọi với cấu hình riêng
if (!isTRUE(getOption("ckd.chi_nap_ham"))) ket_qua_sap_xep <- sap_xep(SAP_XEP)
