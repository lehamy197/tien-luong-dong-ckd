# =============================================================================
# chan_doan_loi.R - IN THÔNG TIN ĐỂ TÌM LỖI ĐỌC DỮ LIỆU (đã che mã số, không in họ tên)
# Chạy SAU chay_nhanh.R. Bấm Source. Kết quả in ra Console và lưu vào file
#   chay_thu/chan_doan.txt  (hoặc chan_doan.txt nếu CHE_DO = "toan_bo")
# Trước khi chia sẻ tệp đó, cần xem lại để chắc chắn không có họ tên hay mã bệnh nhân.
# =============================================================================

CHE_DO <- "tu_dong"      # "tu_dong": lấy kết quả chạy toàn bộ nếu đã có, nếu chưa thì lấy kết quả chạy thử
                         # hoặc ghi rõ "thu" / "toan_bo"
if (!is.null(getOption("ckd.che_do_chan_doan"))) CHE_DO <- getOption("ckd.che_do_chan_doan")   # khi gọi từ chay_nhanh.R

local({
  f <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
  if (is.na(f) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p) && basename(p) == "chan_doan_loi.R") f <- p
  }
  if (!is.na(f)) setwd(dirname(f))
})
canh_bao_cu <- get0("last.warning", envir = baseenv())   # cảnh báo của lần chạy chay_nhanh.R vừa rồi
source("ham_xu_ly.R", encoding = "UTF-8")

if (CHE_DO == "tu_dong") CHE_DO <- if (file.exists("ket_qua/benh_nhan.csv")) "toan_bo" else "thu"
message("Đang chẩn đoán kết quả chạy: ", CHE_DO)
goc    <- if (CHE_DO == "thu") "chay_thu" else "."
p_dich <- file.path(goc, "du_lieu_goc")
p_khoa <- file.path(goc, if (CHE_DO == "thu") "khoa" else "khoa_lien_ket_KHONG_CHIA_SE")
p_kq   <- file.path(goc, "ket_qua")

dong_ra <- character()
ghi <- function(...) { s <- paste0(...); cat(s, "\n"); dong_ra <<- c(dong_ra, s) }
tieu_de <- function(s) ghi("\n==================== ", s, " ====================")
che <- function(x) gsub("\\d", "#", x)                       # che mọi chữ số
hinh_dang <- function(x) gsub("\\d", "#", gsub("\\p{L}", "a", x, perl = TRUE))   # che cả chữ lẫn số, chỉ giữ "hình dạng"
doc <- function(f) read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
in_bang <- function(df) { if (!nrow(df)) { ghi("  (không có)"); return(invisible()) }
  cu <- options(width = 250); on.exit(options(cu))
  for (l in capture.output(print(as.data.frame(df), row.names = FALSE))) ghi("  ", l) }

MAU_TEN_PHIEU <- "^\\s*(PHIẾU|GIẤY|BẢNG KÊ|ĐƠN THUỐC|BỆNH ÁN|TÓM TẮT|KẾT QUẢ|BIÊN BẢN|TỜ |SỔ |HÓA ĐƠN|BIÊN LAI|TRÍCH)"
ten_phieu <- function(pages) {                  # chỉ lấy dòng tiêu đề phiếu (không có họ tên)
  l <- unlist(str_split(pages, "\n"))
  l <- l[str_detect(l, MAU_TEN_PHIEU)]
  l <- map_chr(str_split(str_trim(l), "\\s{2,}"), 1)     # chỉ lấy cụm tiêu đề, bỏ các ô bên cạnh
  che(str_trunc(str_squish(l), 60))
}
nhan_ma <- function(pages) {                    # nhãn "Mã ...:" kèm giá trị đã che số
  m <- do.call(rbind, str_match_all(pages, "(?i)(m[ãa]\\s?[^\\n:]{0,25}):\\s*(\\S{0,20})"))
  if (is.null(m) || !nrow(m)) return(character())
  paste0(che(str_squish(m[, 2])), ": ", hinh_dang(m[, 3]))
}
dem <- function(x, n = 15) { if (!length(x)) return(tibble(gia_tri = character(), so_lan = integer()))
  head(count(tibble(gia_tri = x), gia_tri, name = "so_lan", sort = TRUE), n) }

dm   <- tryCatch(doc(file.path(p_khoa, "danh_muc_file.csv")), error = function(e) NULL)
khoa <- tryCatch(doc(file.path(p_khoa, "khoa_lien_ket.csv")), error = function(e) NULL)
bn   <- tryCatch(doc(file.path(p_kq, "benh_nhan.csv")), error = function(e) NULL)
dc   <- tryCatch(doc(file.path(p_khoa, "doi_chieu_benh_nhan.csv")), error = function(e) NULL)
cd   <- tryCatch(doc(file.path(p_kq, "chan_doan.csv")), error = function(e) NULL)
if (is.null(dm) || is.null(bn)) stop("Chưa thấy kết quả trong '", goc, "'. Hãy chạy chay_nhanh.R trước.")

tieu_de("0. CẢNH BÁO CỦA LẦN CHẠY TRƯỚC")
if (length(canh_bao_cu)) {
  cb <- che(paste0(str_trunc(str_squish(names(canh_bao_cu)), 150), "  [trong: ",
                   map_chr(canh_bao_cu, ~ str_trunc(paste(deparse(.x)[1], collapse = ""), 60)), "]"))
  in_bang(dem(cb, 20))
} else ghi("  (không có hoặc đã bị xóa - R chỉ giữ cảnh báo của lệnh gần nhất)")

tieu_de("A. VẤN ĐỀ Ở MỨC FILE (đếm theo loại)")
in_bang(dm %>% transmute(loai, van_de = che(coalesce(van_de, "(không)"))) %>%
          separate_rows(van_de, sep = ";") %>% count(loai, van_de, name = "so_file"))

tieu_de("B. TRANG PDF KHÔNG RÕ MÃ BỆNH NHÂN")
f_kr <- list.files(file.path(p_dich, "chua_xac_dinh", "pdf_trang_khong_ro_ma"), full.names = TRUE)
ghi("  Số file: ", length(f_kr))
if (length(f_kr)) {
  pg <- unlist(map(f_kr, ~ stri_trans_nfc(pdf_text(.x))))
  ghi("  Số trang: ", length(pg), "; số ký tự trung bình mỗi trang: ", round(mean(nchar(pg))))
  ghi("  Loại phiếu nhận ra được:"); in_bang(dem(coalesce(map_chr(pg, nhan_dien_loai_trang), "(không nhận ra)")))
  ghi("  Tiêu đề phiếu:"); in_bang(dem(ten_phieu(pg)))
  ghi("  Các nhãn 'Mã ...' xuất hiện (đã che số):"); in_bang(dem(nhan_ma(pg), 25))
}

tieu_de("C. BẢNG TÍNH KHÔNG THẤY BẢNG XÉT NGHIỆM")
f_bt <- list.files(file.path(p_dich, "chua_xac_dinh"), pattern = "\\.(xlsx|xls|csv|dat)$", recursive = TRUE, full.names = TRUE)
ghi("  Số file: ", length(f_bt))
for (f in f_bt) {
  ghi("  --- ", che(basename(dirname(f))), " / file ", che(str_extract(basename(f), "^\\d+")))
  tf <- tempfile(fileext = paste0(".", tools::file_ext(f))); file.copy(f, tf)
  sh <- tryCatch(excel_sheets(tf), error = function(e) character())
  if (!length(sh)) { ghi("    không mở được bằng readxl"); next }
  for (s in head(sh, 5)) {
    x <- tryCatch(suppressMessages(read_excel(tf, sheet = s, col_names = FALSE, col_types = "text", n_max = 4)),
                  error = function(e) NULL)
    if (is.null(x)) { ghi("    sheet lỗi"); next }
    ghi("    sheet ", che(s), ": ", ncol(x), " cột. Hàng 1 (đã che số) và 'hình dạng' hàng 2–3 (chữ → a, số → #):")
    o <- function(i) coalesce(as.character(unlist(x[i, seq_len(min(6, ncol(x)))])), "")
    if (nrow(x) >= 1) ghi("      Hàng 1, mọi cột: ", paste(che(str_trunc(coalesce(as.character(unlist(x[1, ])), ""), 25)), collapse = " | "))
    for (i in seq_len(min(3, nrow(x)))[-1]) ghi("      | ", paste(hinh_dang(str_trunc(o(i), 25)), collapse = " | "))
  }
}

tieu_de("C2. FILE XUẤT TỪ HỆ THỐNG XÉT NGHIỆM ĐÃ ĐỌC ĐƯỢC")
lis <- tryCatch(doc(file.path(p_khoa, "cach_doc_file_he_thong_xn.csv")), error = function(e) NULL)
if (is.null(lis)) ghi("  (không có)") else for (i in seq_len(nrow(lis))) {
  r <- lis[i, ]
  ghi("  --- kiểu ", r$kieu, ": ", r$so_hang, " hàng, ", r$so_benh_nhan, " bệnh nhân, ", r$so_ket_qua, " kết quả")
  ghi("    cột mã BN = '", r$cot_ma_bn, "', mã BP = '", r$cot_ma_bp, "', ngày = '", r$cot_ngay,
      "', tên XN = '", r$cot_ten_xn, "', kết quả = '", r$cot_ket_qua, "', số cột xét nghiệm = ", r$so_cot_xet_nghiem)
  ghi("    tiêu đề các cột: ", che(str_trunc(r$tat_ca_tieu_de_cot, 600)))
}

tieu_de("I. TÓM TẮT NHÓM NGHIÊN CỨU (số đếm)")
so_do <- tryCatch(doc(file.path(p_kq, "so_do_loc.csv")), error = function(e) NULL)
if (!is.null(so_do)) { in_bang(select(so_do, buoc, con_lai, bi_loai)); ghi("  Ghi chú bước cuối: ", coalesce(so_do$ghi_chu[nrow(so_do)], "")) }
la <- function(x) x %in% "TRUE"
doc_bn <- bn %>% filter(la(nhom_phan_tich_doc))
ghi("  Nhóm phân tích dọc: ", nrow(doc_bn), " bệnh nhân")
if (nrow(doc_bn)) {
  tk <- function(x) { x <- suppressWarnings(as.numeric(x)); x <- x[!is.na(x)]
    if (!length(x)) return("(không có)")
    paste0("trung vị ", round(median(x), 1), " [", round(quantile(x, .25), 1), "–", round(quantile(x, .75), 1), "], min ", round(min(x), 1), ", max ", round(max(x), 1)) }
  ghi("  Tuổi tại t0: ", tk(doc_bn$tuoi_t0))
  ghi("  Giới: ", paste(names(table(doc_bn$gioi)), table(doc_bn$gioi), collapse = ", "))
  ghi("  Thời gian theo dõi (năm): ", tk(doc_bn$theo_doi_nam))
  ghi("  Số lần đo eGFR / bệnh nhân: ", tk(doc_bn$so_lan_egfr))
  ghi("  Số lần đo ACR / bệnh nhân: ", tk(doc_bn$so_lan_acr))
  ghi("  eGFR tại t0: ", tk(doc_bn$egfr_t0))
  ghi("  Tình trạng CKD tại t0: ", paste(names(table(coalesce(doc_bn$ckd_luc_t0, "NA"))), table(coalesce(doc_bn$ckd_luc_t0, "NA")), collapse = ", "))
  ghi("  Nguồn tuổi/giới: ", paste(names(table(coalesce(doc_bn$nguon_nhan_khau, "NA"))), table(coalesce(doc_bn$nguon_nhan_khau, "NA")), collapse = ", "))
  ghi("  ĐTĐ theo ICD / thuốc / HbA1c: ", sum(la(doc_bn$dtd_theo_icd)), " / ", sum(la(doc_bn$dtd_theo_thuoc)), " / ", sum(la(doc_bn$dtd_theo_hba1c)))
  for (v in c("egfr_xac_nhan_A", "egfr_xac_nhan_B", "acr_xac_nhan_A", "acr_xac_nhan_B", "ckd_xac_nhan_A", "ckd_xac_nhan_B",
              "giam_egfr_xac_nhan", "egfr_duoi_15_xac_nhan", "ngay_krt_dau", "ngay_tu_vong"))
    if (v %in% names(doc_bn)) ghi(sprintf("  %-24s có biến cố: %d", v, sum(!is.na(doc_bn[[v]]) & doc_bn[[v]] != "")))
}
mm <- bn %>% filter(la(nhom_tien_luong_moi_mac))
ghi("\n  NHÓM TIÊN LƯỢNG MỚI MẮC: ", nrow(mm), " bệnh nhân")
if (nrow(mm)) {
  co <- function(v) if (v %in% names(mm)) sum(!is.na(mm[[v]]) & mm[[v]] != "") else NA
  ghi("  Thời gian theo dõi (năm): ", tk(mm$theo_doi_nam), "; số lần eGFR: ", tk(mm$so_lan_egfr))
  ghi("  eGFR tại t0: ", tk(mm$egfr_t0), "; có ACR quanh t0: ", sum(!is.na(suppressWarnings(as.numeric(mm$acr_t0)))))
  ghi("  Biến cố eGFR < 60 kéo dài: quy tắc A = ", co("egfr_xac_nhan_A"), ", quy tắc B = ", co("egfr_xac_nhan_B"),
      "; có ít nhất 1 lần eGFR < 60: ", co("egfr_bat_thuong_dau"))
  ghi("  Biến cố CKD (eGFR hoặc ACR) kéo dài: A = ", co("ckd_xac_nhan_A"), ", B = ", co("ckd_xac_nhan_B"),
      "; ACR ≥ 30 kéo dài: A = ", co("acr_xac_nhan_A"))
  ghi("  Giảm eGFR ≥ 40%: ", co("giam_egfr_xac_nhan"))
}
cs <- tryCatch(doc(file.path(p_kq, "chi_so_theo_ngay.csv")), error = function(e) NULL)
if (!is.null(cs)) {
  ghi("  Ngày lấy mẫu: ", nrow(cs), "; nghi cấp tính: ", sum(la(cs$nghi_cap_tinh)), " (",
      round(100 * mean(la(cs$nghi_cap_tinh)), 1), "%)")
  ly <- unlist(str_split(na.omit(cs$ly_do_nghi_cap), ";"))
  if (length(ly)) in_bang(dem(ly))
}

tieu_de("J. ƯỚC TÍNH NHÓM TIÊN LƯỢNG MỚI MẮC THEO CÁCH CHỌN t0")
if (!is.null(cs) && nrow(doc_bn)) {
  d <- cs %>% filter(ma_nc %in% doc_bn$ma_nc, !la(nghi_cap_tinh)) %>%
    transmute(ma_nc, ngay = as.Date(ngay_mau), egfr = as.numeric(egfr), acr = as.numeric(acr))
  uoc_tinh <- function(cach, cua_so) {
    map_dfr(split(d, d$ma_nc), function(x) {
      e <- x %>% filter(!is.na(egfr)) %>% arrange(ngay); a <- x %>% filter(!is.na(acr))
      if (!nrow(e)) return(NULL)
      t0 <- if (cach == "egfr_dau_tien") e$ngay[1] else {
        ok <- map_lgl(e$ngay, ~ any(abs(as.numeric(a$ngay - .x)) <= cua_so)); if (!any(ok)) return(NULL); e$ngay[which(ok)[1]] }
      e0 <- e$egfr[e$ngay == t0][1]
      a0 <- if (nrow(a)) { k <- which.min(abs(as.numeric(a$ngay - t0))); if (abs(as.numeric(a$ngay[k] - t0)) <= cua_so) a$acr[k] else NA } else NA
      sau <- x %>% filter(ngay > t0)
      tibble(khong_ckd = e0 >= 60 & !is.na(a0) & a0 < 30, chua_ro = e0 >= 60 & is.na(a0),
             co_ckd = e0 < 60 | (!is.na(a0) & a0 >= 30),
             co_do_sau = sum(!is.na(sau$egfr)) + sum(!is.na(sau$acr)) >= 2,
             bat_thuong_sau = any(sau$egfr < 60 | sau$acr >= 30, na.rm = TRUE))
    })
  }
  kq <- map_dfr(list(c("egfr_dau_tien", 90), c("egfr_dau_tien", 180), c("egfr_dau_tien", 365),
                     c("egfr_va_acr_dau_tien", 90), c("egfr_va_acr_dau_tien", 180)), function(p) {
    u <- uoc_tinh(p[1], as.numeric(p[2]))
    tibble(cach_chon_t0 = p[1], cua_so_acr_ngay = p[2], co_t0 = nrow(u), co_ckd_t0 = sum(u$co_ckd), chua_ro = sum(u$chua_ro),
           khong_ckd_t0 = sum(u$khong_ckd), `trong_do_co_>=2_lan_do_sau` = sum(u$khong_ckd & u$co_do_sau),
           `trong_do_co_bat_thuong_sau` = sum(u$khong_ckd & u$bat_thuong_sau))
  })
  in_bang(kq)
  ghi("  (khong_ckd_t0 = eGFR ≥ 60 và có ACR < 30 trong cửa sổ; 'trong_do_co_bat_thuong_sau' là số có ít nhất một lần bất thường",
      " sau t0, chưa áp quy tắc 90 ngày - chỉ để ước lượng số biến cố)")
}

tieu_de("K. TÊN GỐC VÀ PHÂN BỐ GIÁ TRỊ CỦA XÉT NGHIỆM THẬN / ĐƯỜNG HUYẾT")
xd <- tryCatch(doc(file.path(p_kq, "xet_nghiem_dai.csv")), error = function(e) NULL)
if (!is.null(xd)) {
  q <- function(x, p) round(quantile(x, p, na.rm = TRUE, names = FALSE), 1)
  kk <- xd %>% filter(ma_chuan %in% c("creat_mau", "acr", "albumin_nieu", "creat_nieu", "upcr", "protein_nieu",
                                      "egfr_bv", "cystatin_c", "hba1c", "crp", "procalcitonin", "troponin", "nt_probnp")) %>%
    mutate(gt = suppressWarnings(as.numeric(gia_tri))) %>%
    group_by(ma_chuan, ten_goc = str_trunc(ten_goc, 45)) %>%
    summarise(n = n(), so = sum(!is.na(gt)), p5 = q(gt, .05), p25 = q(gt, .25), p50 = q(gt, .5),
              p75 = q(gt, .75), p95 = q(gt, .95), ngoai_khoang = sum(co_ngoai_khoang %in% "TRUE"), .groups = "drop") %>%
    arrange(ma_chuan, desc(n))
  in_bang(kk)
}
tieu_de("L. KHOA / PHÒNG CHỈ ĐỊNH XÉT NGHIỆM (tinh_la_ngoai_tru = FALSE → bị coi là bối cảnh cấp tính)")
in_bang(tryCatch(head(doc(file.path(p_kq, "khoa_chi_dinh_xet_nghiem.csv")), 30), error = function(e) tibble()))

writeLines(dong_ra, file.path(goc, "chan_doan.txt"), useBytes = FALSE)   # lưu sớm phần quan trọng
if (!isTRUE(getOption("ckd.chan_doan_nhanh"))) message("\n(Đã lưu phần I–L. Mục D–E đọc lại toàn bộ PDF, có thể mất 5–15 phút ...)")

if (!isTRUE(getOption("ckd.chan_doan_nhanh"))) {
tieu_de("D. LOẠI PHIẾU TRONG TẤT CẢ BỆNH ÁN ĐÃ SẮP XẾP")
f_ba <- list.files(file.path(p_dich, "benh_an"), pattern = "\\.pdf$", full.names = TRUE)
pg_ba <- map(f_ba, ~ stri_trans_nfc(pdf_text(.x)))
loai_ba <- map(pg_ba, ~ map_chr(.x, nhan_dien_loai_trang))
ghi("  Số bệnh nhân có PDF: ", length(f_ba), "; tổng số trang: ", sum(lengths(pg_ba)))
in_bang(dem(coalesce(unlist(loai_ba), "(trang tiếp nối)"), 30))
ghi("  Tiêu đề của các phiếu chưa có bộ đọc riêng (phieu_khac / khong_ro):")
la_khac <- unlist(map2(pg_ba, loai_ba, ~ .x[.y %in% c("phieu_khac", "khong_ro")]))
in_bang(dem(ten_phieu(la_khac), 20))

tieu_de("E. BỆNH NHÂN CÓ PDF NHƯNG KHÔNG ĐỌC ĐƯỢC PHIẾU KHÁM / BẢNG KÊ")
id_pdf <- str_remove(basename(f_ba), "\\.pdf$")
co_ba <- if (!is.null(khoa)) khoa$ma_bn[match(bn$ma_nc[bn$co_file_benh_an == "TRUE"], khoa$ma_nc)] else character()
thieu <- which(!id_pdf %in% co_ba)
ghi("  Số bệnh nhân: ", length(thieu))
for (k in seq_along(thieu)) {
  i <- thieu[k]
  ma_nc <- if (!is.null(khoa)) coalesce(khoa$ma_nc[match(id_pdf[i], khoa$ma_bn)], paste0("BN_chua_co_ma_", k)) else paste0("BN_", k)
  ghi("  --- ", ma_nc, ": ", length(pg_ba[[i]]), " trang")
  in_bang(dem(coalesce(loai_ba[[i]], "(trang tiếp nối)")))
  ghi("    Tiêu đề phiếu:"); in_bang(dem(ten_phieu(pg_ba[[i]]), 10))
  ghi("    Nhãn 'Mã ...':"); in_bang(dem(nhan_ma(pg_ba[[i]]), 10))
}

}  # hết phần đọc lại PDF (D–E)

tieu_de("F. BỆNH NHÂN CÓ BỆNH ÁN NHƯNG KHÔNG ĐƯỢC XÁC ĐỊNH ĐÁI THÁO ĐƯỜNG")
khong_dtd <- bn %>% filter(co_file_benh_an == "TRUE", co_dtd != "TRUE")
ghi("  Số bệnh nhân: ", nrow(khong_dtd), " (trong đó có cả file xét nghiệm: ", sum(khong_dtd$co_file_xet_nghiem == "TRUE"), ")")
ghi("  ... có HbA1c ≥ 6,5% ở ≥ 2 ngày (sẽ được nhận nếu thêm tiêu chí \"hba1c\"): ", sum(la(khong_dtd$dtd_theo_hba1c)))
if (!is.null(cd) && nrow(khong_dtd)) {
  so_luot <- map_int(khong_dtd$ma_nc, ~ n_distinct(cd$ma_luot[cd$ma_nc == .x]))
  ghi("  ... không có lượt khám nào đọc được (chỉ có phiếu nội trú / xét nghiệm): ", sum(so_luot == 0))
  for (m in khong_dtd$ma_nc[so_luot > 0]) {
    x <- cd %>% filter(ma_nc == m)
    ghi("  --- ", m, ": ", n_distinct(x$ma_luot), " lượt khám; mã ICD: ", paste(sort(unique(x$icd)), collapse = ", "))
  }
}

tieu_de("G. TÊN XÉT NGHIỆM CHƯA ÁNH XẠ")
in_bang(tryCatch(head(doc(file.path(p_kq, "xet_nghiem_chua_anh_xa.csv")), 40), error = function(e) tibble()))

tieu_de("H. KIỂM TRA CHẤT LƯỢNG (đếm theo loại vấn đề)")
in_bang(tryCatch(doc(file.path(p_kq, "kiem_tra_chat_luong.csv")) %>% count(van_de, name = "so_benh_nhan"),
                 error = function(e) tibble()))
in_bang(tryCatch(doc(file.path(p_kq, "tom_tat_qc.csv")), error = function(e) tibble()))

writeLines(dong_ra, file.path(goc, "chan_doan.txt"), useBytes = FALSE)
message("\nĐã lưu: ", normalizePath(file.path(goc, "chan_doan.txt")))
