# =============================================================================
# ham_xu_ly.R - Các hàm xử lý dữ liệu bệnh thận mạn ở người đái tháo đường
# Nguồn: file xét nghiệm (.xlsx, mỗi bệnh nhân 1 file) + bệnh án in (.pdf)
#        xuất từ hệ thống thông tin bệnh viện.
# Không chạy trực tiếp file này - hãy chạy chay_pipeline.R.
# Yêu cầu: R >= 4.2 (để đọc tiếng Việt UTF-8 trên Windows).
# =============================================================================

suppressPackageStartupMessages({
  library(readxl); library(pdftools); library(dplyr); library(tidyr)
  library(stringr); library(stringi); library(purrr); library(readr)
  library(lubridate); library(tibble)
})

# -----------------------------------------------------------------------------
# 0. TIỆN ÍCH
# -----------------------------------------------------------------------------

# Chuẩn hóa chữ: NFC, chữ thường, bỏ dấu (đ -> d), gộp khoảng trắng
chuan_hoa_chu <- function(x) {
  x <- stri_trans_nfc(as.character(x))
  x <- stri_trans_general(stri_trans_tolower(x), "Latin-ASCII")
  str_trim(str_replace_all(x, "\\s+", " "))
}

gon <- function(x) str_squish(stri_trans_nfc(x))

# Lấy nhóm thứ `nhom` của regex đầu tiên khớp; NA nếu không khớp
lay <- function(text, mau, nhom = 1) {
  if (length(text) == 0 || is.na(text)) return(NA_character_)
  m <- str_match(text, regex(mau, dotall = FALSE))
  if (is.na(m[1, 1])) NA_character_ else str_trim(m[1, nhom + 1])
}

so <- function(x) suppressWarnings(as.numeric(str_replace(x, ",", ".")))

ghi_csv <- function(df, duong_dan) {
  readr::write_excel_csv(df, duong_dan, na = "")   # UTF-8 có BOM, Excel mở đúng tiếng Việt
}

chuan_hoa_gioi <- function(x) {
  x <- chuan_hoa_chu(x)
  case_when(str_detect(x, "\\bnu\\b") ~ "nu",
            str_detect(x, "\\bnam\\b") ~ "nam",
            TRUE ~ NA_character_)
}

mode_chu <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  names(sort(table(x), decreasing = TRUE))[1]
}

# -----------------------------------------------------------------------------
# 1. XÉT NGHIỆM (.xlsx): hàng = tên xét nghiệm, cột = mã bệnh phẩm ddmmyy-xxxxxx
# -----------------------------------------------------------------------------

la_ma_bp <- function(v) str_detect(coalesce(as.character(v), ""), "^\\s*\\d{6}-\\d+\\s*$")

# Ngày lấy mẫu suy từ 6 chữ số đầu của mã bệnh phẩm (ddmmyy)
ngay_tu_ma_bp <- function(ma_bp) {
  p <- str_match(ma_bp, "^(\\d{2})(\\d{2})(\\d{2})-")
  suppressWarnings(make_date(2000L + as.integer(p[, 4]), as.integer(p[, 3]), as.integer(p[, 2])))
}

# Tìm mã bệnh nhân trong vài ô (nhãn khối, tên sheet...)
tim_ma_bn_trong_o <- function(o) {
  o <- str_trim(coalesce(as.character(o), ""))
  m <- str_match(o, "(?i)(?:mã ?bn|mã ?nb|mã người bệnh|mã bệnh nhân|mã số người bệnh)\\s*:?\\s*(\\d{6,})")[, 2]
  m <- m[!is.na(m)]
  if (length(m)) return(m[1])
  m <- o[str_detect(o, "^\\d{8,12}$")]
  if (length(m)) m[1] else NA_character_
}

# Hàng nhãn (ví dụ "Mã BN: <10 chữ số>", "Họ tên: ...") - không phải hàng kết quả
la_hang_nhan <- function(r) {
  o <- str_trim(coalesce(as.character(unlist(r)), ""))
  any(str_detect(o, "(?i)mã ?bn|mã ?nb|mã người bệnh|mã bệnh nhân|mã số người bệnh|họ tên|họ và tên")) ||
    any(str_detect(o, "^\\d{8,12}$"))
}

# Đọc các "khối" xét nghiệm trong một file: mỗi khối có một hàng tiêu đề chứa mã bệnh phẩm.
# Một sheet có thể chứa nhiều khối (nhiều bệnh nhân xếp chồng); một file có thể có nhiều sheet.
doc_khoi_xet_nghiem <- function(duong_dan, ten_file = basename(duong_dan)) {
  ma_file <- str_extract(ten_file, "\\d{6,}")
  out <- list()
  for (sh in excel_sheets(duong_dan)) {
    raw <- suppressMessages(read_excel(duong_dan, sheet = sh, col_names = FALSE,
                                       col_types = "text", .name_repair = "minimal"))
    if (nrow(raw) < 2 || ncol(raw) < 2) next
    raw <- as.data.frame(raw, stringsAsFactors = FALSE)
    hang_td <- which(apply(raw, 1, function(r) any(la_ma_bp(r))))
    if (!length(hang_td)) next
    ma_sheet <- str_extract(sh, "\\d{6,}")
    for (k in seq_along(hang_td)) {
      h <- hang_td[k]
      het <- if (k < length(hang_td)) hang_td[k + 1] - 1 else nrow(raw)
      tieu_de <- str_trim(as.character(raw[h, ]))
      cot_mau <- which(la_ma_bp(tieu_de))
      cot_ten <- which(chuan_hoa_chu(tieu_de) %in% c("ten xet nghiem", "ten xn", "xet nghiem"))[1]
      if (is.na(cot_ten)) cot_ten <- setdiff(seq_along(tieu_de), cot_mau)[1]
      # nhãn khối: các ô khác mã bệnh phẩm ở hàng tiêu đề + các "hàng nhãn" trong 3 hàng phía trên
      tren <- if (h > 1) max(1, h - 3):(h - 1) else integer()
      tren <- tren[map_lgl(tren, ~ la_hang_nhan(raw[.x, ]))]
      ma_nhan <- tim_ma_bn_trong_o(c(tieu_de[-cot_mau], unlist(raw[tren, ], use.names = FALSE)))
      if (het <= h) next
      dong <- (h + 1):het
      dong <- dong[!map_lgl(dong, ~ la_hang_nhan(raw[.x, ]))]   # bỏ hàng nhãn của khối kế tiếp
      if (!length(dong)) next
      than <- raw[dong, , drop = FALSE]
      ten <- str_trim(as.character(than[[cot_ten]]))
      dl <- map_dfr(cot_mau, function(j) tibble(hang = seq_along(ten), ten_goc = ten, ma_bp = tieu_de[j],
                                                ket_qua_goc = str_trim(as.character(than[[j]]))))
      out[[length(out) + 1]] <- list(sheet = sh, khoi = k, ma_nhan = ma_nhan, ma_sheet = ma_sheet,
                                     ma_file = ma_file, du_lieu = dl)
    }
  }
  out
}

# -----------------------------------------------------------------------------
# 1b. FILE XUẤT TỪ HỆ THỐNG XÉT NGHIỆM (LIS): mỗi hàng là một mẫu hoặc một kết quả,
#     có cột mã bệnh nhân (PID / Mã BN) và mã bệnh phẩm (SID / Mã BP). Nhiều bệnh nhân trong một file.
# -----------------------------------------------------------------------------
COT_MA_BN  <- "^(pid|ma ?bn|ma benh nhan|ma nguoi benh|ma nb|ma so nguoi benh|ma so benh nhan)$"
COT_MA_BP  <- "^(sid|ma ?bp|ma benh pham|ma mau|barcode|ma vach|so phieu|ma phieu)$"
COT_NGAY   <- "^(ngay|thoi gian)( (nhan|lay|chi dinh|tra|xet nghiem|duyet|thuc hien).*)?$"
COT_TEN_XN <- "^(ten (xet nghiem|xn|chi so|dich vu|test)|xet nghiem|chi so|test name)$"
COT_KQ     <- "^(ket qua|kq|gia tri|result)$"
# cột thông tin hành chính / không phải kết quả (so khớp phần đầu tên cột)
COT_META   <- paste0("^(stt|tt|pid|sid|ho ten|ho va ten|ten benh nhan|ten nguoi benh|ten bn|tuoi|nam sinh|ngay sinh|gioi|",
                     "dia chi|doi tuong|khoa|phong|noi |bac si|bs|nguoi |chan doan|don vi|dvt|tham chieu|khoang tham chieu|",
                     "cstc|binh thuong|ghi chu|may|ma |so the|so bhyt|the bhyt|bhyt|dien thoai|sdt|so dt|so dien thoai|",
                     "cccd|cmnd|trang thai|nghe nghiep|dan toc|quoc tich|ngay|thoi gian|gio|ket luan|nhan xet|loai mau|",
                     "mau benh pham|benh pham|gt$|chuan doan|t/g|tg |da in|du kq|tra kq|user|duyet|da duyet|in kq|thanh tien)")
# tên khoa/phòng được coi là ngoại trú (không phải bối cảnh cấp tính)
# (PK = phòng khám; "P226", "Phòng 114B" = số phòng khám; TTKTC = trung tâm khám theo yêu cầu)
MAU_KHOA_NGOAI_TRU <- paste0("kham benh|ngoai tru|phong kham|kkb|kham theo yeu cau|kham chuyen khoa|kham dich vu|kham bhyt|",
                             "tu van|\\bpk\\b|ttktc|^p ?[0-9]+[a-z]?\\b|^phong [0-9]+[a-z]?\\b")
# giá trị trông giống kết quả xét nghiệm (số, hoặc kết quả định tính ngắn) - để không lấy nhầm cột họ tên
la_gia_tri_xn <- function(v) {
  v <- chuan_hoa_chu(v)
  str_detect(v, "^[<>]?=?\\s*-?[0-9]+([.,][0-9]+)?\\s*$") |
    str_detect(v, "^(am tinh|duong tinh|neg(ative)?|pos(itive)?|normal|binh thuong|trace|vet|\\+{1,4}|[0-9]\\+|[0-9]+-[0-9]+|[a-z]{1,3})$")
}

ngay_tu_o <- function(x) {   # số seri Excel hoặc chuỗi ngày dd/mm/yyyy [hh:mm]
  x <- str_trim(as.character(x))
  so_seri <- suppressWarnings(as.numeric(x))
  d <- as.Date(ifelse(!is.na(so_seri) & so_seri > 20000 & so_seri < 80000, so_seri, NA), origin = "1899-12-30")
  chu <- is.na(d) & !is.na(x)
  d[chu] <- suppressWarnings(as.Date(parse_date_time(x[chu], c("dmy HMS", "dmy HM", "dmy", "ymd HMS", "ymd"), quiet = TRUE)))
  d
}

doc_bang_lis <- function(duong_dan) {
  out <- list()
  for (sh in excel_sheets(duong_dan)) {
    raw <- suppressMessages(read_excel(duong_dan, sheet = sh, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
    if (nrow(raw) < 2 || ncol(raw) < 3) next
    raw <- as.data.frame(raw, stringsAsFactors = FALSE)
    dau <- seq_len(min(15, nrow(raw)))
    h <- dau[map_lgl(dau, function(i) { cd <- chuan_hoa_chu(unlist(raw[i, ]))
      any(str_detect(cd, COT_MA_BN), na.rm = TRUE) && (any(str_detect(cd, COT_MA_BP), na.rm = TRUE) || any(str_detect(cd, COT_NGAY), na.rm = TRUE)) })][1]
    if (is.na(h)) next
    td <- coalesce(chuan_hoa_chu(unlist(raw[h, ])), "")
    cot <- function(mau) which(str_detect(td, mau))[1]
    c_bn <- cot(COT_MA_BN); c_bp <- cot(COT_MA_BP); c_ngay <- cot(COT_NGAY)
    c_ten <- cot(COT_TEN_XN); c_kq <- cot(COT_KQ)
    c_tuoi <- cot("^tuoi$"); c_gioi <- cot("^(gioi( tinh)?|gt)$"); c_ns <- cot("^(ngay sinh|nam sinh)$"); c_khoa <- cot("^(khoa|khoa phong|noi chi dinh)$")
    if (is.na(c_khoa) && (is.na(c_ten) || is.na(c_kq))) c_khoa <- cot("^don vi( chi dinh)?$")   # bảng rộng: "Đơn vị" = nơi chỉ định
    d <- raw[-(1:h), , drop = FALSE]
    d <- d[!is.na(d[[c_bn]]) & str_detect(str_trim(d[[c_bn]]), "^\\d{6,}$"), , drop = FALSE]
    if (!nrow(d)) next
    ngay <- if (!is.na(c_ngay)) ngay_tu_o(d[[c_ngay]]) else as.Date(rep(NA, nrow(d)))
    sid <- if (!is.na(c_bp)) str_trim(d[[c_bp]]) else rep(NA_character_, nrow(d))
    ma_bp <- ifelse(la_ma_bp(sid), sid,
                    ifelse(is.na(ngay), NA_character_,
                           paste0(format(ngay, "%d%m%y"), "-", coalesce(na_if(gsub("\\D", "", sid), ""),
                                                                        sprintf("9%05d", seq_len(nrow(d)))))))
    co_so <- function(j) if (is.na(j)) rep(NA_character_, nrow(d)) else str_trim(as.character(d[[j]]))
    goc <- tibble(ma_bn = str_trim(d[[c_bn]]), ma_bp = ma_bp, ngay = ngay, khoa = co_so(c_khoa))
    if (!is.na(c_ten) && !is.na(c_kq)) {
      kieu <- "dai"
      dl <- goc %>% mutate(ten_goc = co_so(c_ten), ket_qua_goc = co_so(c_kq))
      cot_xn <- character()
    } else {
      j_xn <- which(td != "" & !str_detect(td, COT_META))
      j_xn <- j_xn[map_lgl(j_xn, function(j) {        # chỉ giữ cột mà phần lớn giá trị trông như kết quả xét nghiệm
        v <- str_trim(as.character(d[[j]])); v <- v[!is.na(v) & !v %in% c("", "x", "X", "-")]
        length(v) > 0 && mean(la_gia_tri_xn(v)) >= 0.8 })]
      kieu <- if (length(j_xn)) "rong" else "danh_sach_mau"   # danh sách nhận mẫu: chỉ có tuổi/giới, không có kết quả
      cot_xn <- unlist(raw[h, j_xn])
      dl <- if (length(j_xn)) map_dfr(seq_along(j_xn), function(k) mutate(goc, ten_goc = cot_xn[k], ket_qua_goc = co_so(j_xn[k]))) else
        mutate(goc[0, ], ten_goc = character(), ket_qua_goc = character())
    }
    dl <- dl %>% filter(!is.na(ma_bp), !is.na(ten_goc), ten_goc != "",
                        !is.na(ket_qua_goc), !ket_qua_goc %in% c("", "x", "X", "-"))
    nk <- goc %>% mutate(tuoi = so(co_so(c_tuoi)), gioi = chuan_hoa_gioi(co_so(c_gioi)),
                         ngay_sinh = coalesce(ngay_tu_o(co_so(c_ns)),        # chỉ có năm sinh → lấy ngày 1/7
                                              as.Date(ifelse(str_detect(coalesce(co_so(c_ns), ""), "^(19|20)\\d{2}$"),
                                                             paste0(co_so(c_ns), "-07-01"), NA)))) %>%
      select(ma_bn, ma_bp, ngay, tuoi, gioi, ngay_sinh, khoa) %>% distinct()
    out[[length(out) + 1]] <- list(
      sheet = sh, kieu = kieu, du_lieu = dl, nhan_khau = nk,
      mo_ta = tibble(sheet = sh, kieu = kieu, hang_tieu_de = h, so_hang = nrow(d),
                     so_benh_nhan = n_distinct(goc$ma_bn), so_ket_qua = nrow(dl),
                     cot_ma_bn = unlist(raw[h, c_bn]), cot_ma_bp = if (is.na(c_bp)) NA else unlist(raw[h, c_bp]),
                     cot_ngay = if (is.na(c_ngay)) NA else unlist(raw[h, c_ngay]),
                     cot_ten_xn = if (is.na(c_ten)) NA else unlist(raw[h, c_ten]),
                     cot_ket_qua = if (is.na(c_kq)) NA else unlist(raw[h, c_kq]),
                     so_cot_xet_nghiem = length(cot_xn),
                     tat_ca_tieu_de_cot = paste(coalesce(unlist(raw[h, ]), ""), collapse = " | ")))
  }
  out
}

doc_mot_file_xet_nghiem <- function(duong_dan) {
  lis <- doc_bang_lis(duong_dan)                 # thử dạng xuất từ hệ thống xét nghiệm trước
  if (length(lis)) return(map_dfr(lis, function(k)
    transmute(k$du_lieu, ten_goc, ma_bp, ket_qua_goc, ma_bn, file_xn = basename(duong_dan), sheet = k$sheet)))
  map_dfr(doc_khoi_xet_nghiem(duong_dan), function(k)
    mutate(select(k$du_lieu, -hang), ma_bn = coalesce(k$ma_nhan, k$ma_sheet, k$ma_file),
           file_xn = basename(duong_dan), sheet = k$sheet))
}

# Tách giá trị số và dấu kiểm duyệt (<, >); "x" hoặc ô trống = không làm
tach_gia_tri <- function(x) {
  s <- str_trim(coalesce(x, ""))
  khong_lam <- s %in% c("", "x", "X", "-", "--", "_")
  kd <- case_when(str_detect(s, "^<") ~ "<", str_detect(s, "^>") ~ ">", TRUE ~ NA_character_)
  s2 <- str_replace(str_replace(s, "^[<>]=?\\s*", ""), ",", ".")
  gt <- suppressWarnings(as.numeric(s2))
  tibble(khong_lam = khong_lam, gia_tri = round(gt, 6), kiem_duyet = kd,
         la_chu = !khong_lam & is.na(gt))
}

anh_xa_ten_xn <- function(ten_goc, bang) {
  ten_cd <- chuan_hoa_chu(ten_goc)
  ten_cd <- str_trim(str_replace_all(ten_cd, "\\(\\*+\\)", ""))
  duy_nhat <- unique(ten_cd)
  bang <- arrange(bang, thu_tu)
  ma <- map_chr(duy_nhat, function(t) {
    if (is.na(t) || t == "") return(NA_character_)
    k <- which(str_detect(t, regex(bang$mau_regex)))[1]
    if (is.na(k)) NA_character_ else bang$ma_chuan[k]
  })
  ma[match(ten_cd, duy_nhat)]
}

# Sửa đơn vị khi giá trị rõ ràng thuộc đơn vị khác (có gắn cờ)
sua_don_vi <- function(df) {
  df %>% mutate(
    co_doi_don_vi = case_when(
      ma_chuan == "creat_mau" & gia_tri < 15 ~ "mg/dL->umol/L",
      ma_chuan == "glucose"   & gia_tri > 60 ~ "mg/dL->mmol/L",
      ma_chuan == "hba1c"     & gia_tri > 20 ~ "mmol/mol->%",
      TRUE ~ NA_character_),
    gia_tri = case_when(
      co_doi_don_vi == "mg/dL->umol/L" ~ round(gia_tri * 88.4, 2),
      co_doi_don_vi == "mg/dL->mmol/L" ~ round(gia_tri / 18.016, 2),
      co_doi_don_vi == "mmol/mol->%"   ~ round(gia_tri / 10.929 + 2.15, 2),
      TRUE ~ gia_tri))
}

doc_tat_ca_xet_nghiem <- function(thu_muc, bang_xn) {
  files <- list.files(thu_muc, pattern = "\\.xlsx?$", recursive = TRUE, full.names = TRUE)
  files <- bo_file_trung(files[!str_detect(basename(files), "^~\\$")])
  loi <- list()
  xn <- map_dfr(seq_along(files), function(i) {
    f <- files[i]
    if (i %% 200 == 0) message("  ... đã đọc ", i, "/", length(files), " file xét nghiệm")
    tryCatch(doc_mot_file_xet_nghiem(f), error = function(e) {
      loi[[length(loi) + 1]] <<- tibble(file = basename(f), loai = "doc_xlsx", chi_tiet = conditionMessage(e)); NULL })
  })
  if (!nrow(xn)) stop("Không đọc được dòng xét nghiệm nào trong ", thu_muc)
  xn <- bind_cols(xn, tach_gia_tri(xn$ket_qua_goc)) %>%
    filter(!khong_lam, !is.na(ten_goc), ten_goc != "") %>%
    mutate(ma_chuan = anh_xa_ten_xn(ten_goc, bang_xn),
           ngay_mau = ngay_tu_ma_bp(ma_bp)) %>%
    filter(is.na(ma_chuan) | ma_chuan != "_bo_qua_") %>%
    left_join(distinct(select(bang_xn, ma_chuan, don_vi, min_hop_ly, max_hop_ly), ma_chuan, .keep_all = TRUE), by = "ma_chuan") %>%
    sua_don_vi() %>%
    mutate(co_ngoai_khoang = !is.na(gia_tri) & !is.na(min_hop_ly) &
             (gia_tri < min_hop_ly | gia_tri > max_hop_ly)) %>%
    distinct(ma_bn, ma_bp, ten_goc, ket_qua_goc, .keep_all = TRUE)
  list(xn = xn, loi = bind_rows(loi), so_file = length(files))
}

# -----------------------------------------------------------------------------
# 2. BỆNH ÁN (.pdf): tách các phiếu, đọc từng loại phiếu
# -----------------------------------------------------------------------------

MAU_TIEU_DE <- c(
  kham        = "^\\s*PHIẾU KHÁM BỆNH\\s*$",
  bang_ke     = "^\\s*BẢNG KÊ CHI PHÍ",
  ket_qua_xn  = "^\\s*PHIẾU KẾT QUẢ XÉT NGHIỆM",
  don_bhyt    = "^\\s*ĐƠN THUỐC BẢO HIỂM",
  don_nha_thuoc = "^\\s*ĐƠN THUỐC NHÀ THUỐC",
  linh_thuoc  = "^\\s*PHIẾU LĨNH THUỐC",
  hen         = "^\\s*(GIẤY|PHIẾU) HẸN KHÁM LẠI",
  sieu_am     = "^\\s*(PHIẾU (KẾT QUẢ )?SIÊU ÂM|KẾT QUẢ (CHỤP )?SIÊU ÂM)",
  ra_vien     = "^\\s*GIẤY RA VIỆN",
  bao_tu      = "^\\s*GIẤY BÁO TỬ",
  # các phiếu của đợt điều trị nội trú (chỉ in mã bệnh án, có ngày giờ y lệnh)
  noi_tru     = paste0("^\\s*(TỜ ĐIỀU TRỊ|BỆNH ÁN( NỘI| NGOẠI| Y HỌC| ĐIỀU TRỊ)?\\b|TÓM TẮT BỆNH ÁN|PHIẾU THEO DÕI|",
                       "PHIẾU CHĂM SÓC|PHIẾU KHÁM BỆNH VÀO VIỆN|PHIẾU NHẬN ĐỊNH|PHIẾU THỰC HIỆN Y LỆNH|",
                       "PHIẾU CÔNG KHAI|PHIẾU TRUYỀN|PHIẾU SƠ KẾT|BIÊN BẢN HỘI CHẨN|GIẤY CHUYỂN)"),
  phieu_khac  = "^\\s*(PHIẾU|GIẤY|KẾT QUẢ|TỜ|BIÊN BẢN|SỔ)\\s+[\\p{Lu}0-9 ().,/-]{3,}$"
)

nhan_dien_loai_trang <- function(trang) {
  dau <- head(str_split(trang, "\n")[[1]], 18)
  for (k in names(MAU_TIEU_DE)) if (any(str_detect(dau, MAU_TIEU_DE[[k]]))) return(k)
  NA_character_
}

MAU_MA_BN <- "(?i)(?:mã\\s*bn|mã\\s*nb|mã số người bệnh|mã bệnh nhân|mã người bệnh|\\bpid)\\s*:?\\s*(\\d{6,})"
MAU_MA_BA <- "(?i)mã\\s*(?:ba|bệnh án)\\s*:?\\s*([0-9][0-9A-Za-z./-]{4,})"   # mã bệnh án (mã đợt điều trị)

# Bản đồ mã bệnh án -> mã bệnh nhân, học từ các trang in cả hai mã
ban_do_ma_ba <- function(id_in, ba) {
  d <- unique(tibble(ma_ba = ba, ma_bn = id_in) %>% filter(!is.na(ma_ba), !is.na(ma_bn)))
  d %>% group_by(ma_ba) %>% filter(n_distinct(ma_bn) == 1) %>% ungroup() %>% distinct(ma_ba, .keep_all = TRUE)
}

# Gán mã bệnh nhân cho từng trang:
#   1) mã in trên trang; 2) suy từ mã bệnh án; 3) trang tiếp nối lấy mã trang trước;
#   4) các trang đầu file chưa có mã lấy mã của trang có mã đầu tiên; 5) không có gì thì lấy theo tên file
dien_ma_trang <- function(id_in, ba, ban_do = NULL, ma_file = NA_character_) {
  tu_ba <- if (!is.null(ban_do) && nrow(ban_do)) ban_do$ma_bn[match(ba, ban_do$ma_ba)] else rep(NA_character_, length(ba))
  id <- coalesce(id_in, tu_ba)
  nguon <- case_when(!is.na(id_in) ~ "in_tren_trang", !is.na(tu_ba) ~ "qua_ma_benh_an", TRUE ~ NA_character_)
  for (i in seq_along(id)[-1]) if (is.na(id[i]) && !is.na(id[i - 1])) { id[i] <- id[i - 1]; nguon[i] <- "trang_truoc" }
  dau <- which(!is.na(id))[1]
  if (!is.na(dau) && dau > 1) { id[1:(dau - 1)] <- id[dau]; nguon[1:(dau - 1)] <- "trang_sau" }
  if (is.na(dau) && !is.na(ma_file)) { id[] <- ma_file; nguon[] <- "ten_file" }
  list(id = id, in_ma = !is.na(id_in), nguon = nguon)
}

# Mã bệnh nhân của từng trang trong một file PDF
ma_bn_theo_trang <- function(pages, ma_file = NA_character_, ban_do = NULL) {
  id_in <- str_match(pages, MAU_MA_BN)[, 2]
  ba <- str_match(pages, MAU_MA_BA)[, 2]
  bd <- bind_rows(ban_do, ban_do_ma_ba(id_in, ba)) %>% distinct(ma_ba, .keep_all = TRUE)
  dien_ma_trang(id_in, ba, bd, ma_file)
}

# Tách PDF thành các phiếu. Phiếu mới bắt đầu khi gặp tiêu đề phiếu hoặc khi mã bệnh nhân đổi.
tach_phieu <- function(pages, id_trang = rep(NA_character_, length(pages))) {
  loai <- map_chr(pages, nhan_dien_loai_trang)
  doi_bn <- c(FALSE, !is.na(id_trang[-1]) & !is.na(id_trang[-length(id_trang)]) &
                id_trang[-1] != id_trang[-length(id_trang)])
  if (is.na(loai[1])) loai[1] <- "khong_ro"
  loai[doi_bn & is.na(loai)] <- "khong_ro"
  moi <- !is.na(loai)
  id <- cumsum(moi)
  loai <- loai[moi][id]
  tibble(trang = seq_along(pages), phieu = id, loai = loai, text = pages, ma_bn_trang = id_trang) %>%
    group_by(phieu, loai) %>%
    summarise(trang_dau = min(trang), ma_bn_phieu = first(ma_bn_trang),
              text = paste(text, collapse = "\n"), .groups = "drop")
}

ma_ho_so_cua <- function(text) {
  lay(text, "(?:Mã hồ sơ|Số khám bệnh)\\s*:?\\s*(\\d{10})")
}

ngay_tu_ma_ho_so <- function(hs) {
  p <- str_match(hs, "^(\\d{2})(\\d{2})(\\d{2})")
  suppressWarnings(make_date(2000L + as.integer(p[, 2]), as.integer(p[, 3]), as.integer(p[, 4])))
}

ngay_vn <- function(d, m, y, h = NA, mi = NA) {
  ngay <- suppressWarnings(make_date(as.integer(y), as.integer(m), as.integer(d)))
  gio <- if (!is.na(h)) sprintf("%02d:%02d", as.integer(h), as.integer(mi)) else NA_character_
  list(ngay = ngay, gio = gio)
}

# ---- 2a. Phiếu khám bệnh ----------------------------------------------------
doc_thuoc_phieu_kham <- function(text) {
  khoi <- str_match(text, regex("V\\. ĐƠN THUỐC(.*?)(VI\\. GHI CHÚ|VII\\. HẸN|$)", dotall = TRUE))[, 2]
  if (is.na(khoi)) return(tibble())
  dong <- str_split(khoi, "\n")[[1]]
  dong <- dong[!str_detect(dong, "ISOFH|Người in:|^\\s*$|^\\s*\\d+\\s*/\\s*\\d+\\s*$")]
  nguon <- NA_character_; ds <- list(); cur <- NULL
  day_vao <- function() if (!is.null(cur)) ds[[length(ds) + 1]] <<- cur
  for (l in dong) {
    if (str_detect(l, "Đơn thuốc BHYT"))      { nguon <- "bhyt"; next }
    if (str_detect(l, "Đơn thuốc tự nguyện")) { nguon <- "tu_nguyen"; next }
    m <- str_match(l, "^\\s*\\d+\\.\\s+(.+?)\\s+x\\s+([\\d.,]+)\\s+(\\S+)\\s*$")
    if (!is.na(m[1, 1])) {
      day_vao()
      cur <- list(ten_thuoc = gon(m[1, 2]), so_luong = so(m[1, 3]), don_vi = m[1, 4],
                  nguon = nguon, cach_dung = character())
    } else if (!is.null(cur)) {
      cur$cach_dung <- c(cur$cach_dung, gon(l))
    }
  }
  day_vao()
  map_dfr(ds, function(z) tibble(ten_thuoc = z$ten_thuoc, so_luong = z$so_luong,
                                 don_vi = z$don_vi, nguon = z$nguon,
                                 cach_dung = paste(z$cach_dung, collapse = " ")))
}

ma_icd_trong <- function(s) {
  if (is.na(s)) return(character())
  unique(str_match_all(gon(s), "(?<![A-Z0-9])([A-Z]\\d{2}(?:\\.\\d{1,2})?)\\s*-\\s")[[1]][, 2])
}

doc_phieu_kham <- function(text) {
  t <- stri_trans_nfc(text)
  d <- str_match(t, "Đến đăng ký khám bệnh lúc:\\s*(\\d{1,2}) giờ (\\d{1,2}) phút, ngày (\\d{1,2}) tháng (\\d{1,2}) năm (\\d{4})")
  nd <- ngay_vn(d[1, 4], d[1, 5], d[1, 6], d[1, 2], d[1, 3])
  ha <- str_match(t, "Huyết áp:\\s*(\\d{2,3})\\s*/\\s*(\\d{2,3})")
  chan_doan <- str_match(t, regex("III\\. CHẨN ĐOÁN(.*?)IV\\. HƯỚNG", dotall = TRUE))[, 2]
  icd_chinh <- ma_icd_trong(lay(chan_doan, "Bệnh chính:\\s*([^\\n]+)"))
  kem <- str_match(chan_doan, regex("Bệnh kèm theo:(.*)", dotall = TRUE))[, 2]
  qua_trinh <- str_match(t, regex("Quá trình bệnh lý:(.*?)\\n\\s*3\\. Tiền sử", dotall = TRUE))[, 2]
  list(
    vs = tibble(
      ma_bn = lay(t, "Mã BN:\\s*(\\d+)"),
      ngay_sinh = dmy(lay(t, "Sinh ngày:\\s*(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE),
      gioi = chuan_hoa_gioi(lay(t, "Giới tính:\\s*(\\S+)")),
      ngay_kham = nd$ngay, gio_den = nd$gio,
      ly_do_kham = gon(lay(t, "Lý do khám:[ \\t]*([^\\n]*)")),
      qua_trinh_benh_ly = gon(qua_trinh),
      tien_su_ban_than = gon(lay(t, "- Bản thân:[ \\t]*([^\\n]*)")),
      ha_tam_thu = so(ha[1, 2]), ha_tam_truong = so(ha[1, 3]),
      mach = so(lay(t, "Mạch:\\s*(\\d+)\\s*lần")),
      can_nang = so(lay(t, "Cân nặng:\\s*([\\d.,]+)\\s*kg")),
      chieu_cao = so(lay(t, "Chiều cao:\\s*([\\d.,]+)\\s*cm")),
      ngay_hen_tai_kham = dmy(lay(t, "hẹn tái khám vào ngày\\s*(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE),
      icd_chinh_pk = if (length(icd_chinh)) icd_chinh[1] else NA_character_,
      icd_kem_pk = paste(ma_icd_trong(kem), collapse = ";")
    ),
    thuoc = doc_thuoc_phieu_kham(t)
  )
}

# ---- 2b. Bảng kê chi phí ----------------------------------------------------
doc_thuoc_bang_ke <- function(t) {
  dong <- str_split(t, "\n")[[1]]
  muc <- NA_character_; out <- list()
  for (l in dong) {
    h <- str_match(l, "^\\s*\\d+\\.\\s*([^:]+):")
    if (!is.na(h[1, 1])) { muc <- chuan_hoa_chu(h[1, 2]); next }
    if (is.na(muc) || !str_detect(muc, "thuoc")) next
    m <- str_match(l, "^\\s*(\\S.*?)\\s{2,}(Viên|viên|Gói|gói|Ống|ống|Lọ|lọ|Chai|Túi|Bút|bút|Tuýp|Hộp|ml|Cái|Liều|Vỉ)\\s+([\\d.,]+)\\s")
    if (!is.na(m[1, 1])) out[[length(out) + 1]] <-
      tibble(ten_thuoc = gon(m[1, 2]), don_vi = m[1, 3], so_luong = so(str_replace_all(m[1, 4], "\\.", "")))
  }
  bind_rows(out)
}

doc_bang_ke <- function(text) {
  t <- stri_trans_nfc(text)
  den <- str_match(t, "\\(7\\) Đến khám:\\s*(\\d{1,2}) giờ (\\d{1,2}) phút, ngày (\\d{2})/(\\d{2})/(\\d{4})")
  kt  <- str_match(t, "\\(9\\) Kết thúc khám/ điều trị:\\s*(\\d{1,2}) giờ (\\d{1,2}) phút, ngày (\\d{2})/(\\d{2})/(\\d{4})")
  nd <- ngay_vn(den[1, 4], den[1, 5], den[1, 6], den[1, 2], den[1, 3])
  nk <- ngay_vn(kt[1, 4], kt[1, 5], kt[1, 6])
  noi_tru_tu <- lay(t, "\\(8\\) Điều trị ngoại trú/ nội trú từ:[ \\t]*([^\\n]*)")
  kem <- lay(t, "\\(19\\) Mã bệnh kèm theo[ \\t]+([A-Z0-9.;, ]+)")
  list(
    vs = tibble(
      ma_bn = lay(t, "Mã số người bệnh:\\s*(\\d+)"),
      ma_ho_so = lay(t, "Số khám bệnh:\\s*(\\d{10})"),
      tieu_de_bang_ke = gon(lay(t, "(BẢNG KÊ CHI PHÍ[^\\n]*?)(?:\\s{2,}\\d+)?\\s*\\n")),
      khoa = gon(lay(t, "Khoa:\\s*(.+?)(?:\\s{2,}|\\n)")),
      ngay_sinh_bk = dmy(lay(t, "Ngày, tháng, năm sinh:\\s*(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE),
      gioi_bk = chuan_hoa_gioi(lay(t, "Giới tính:\\s*\\d?_?(\\S+)")),
      ngay_den = nd$ngay, gio_den_bk = nd$gio, ngay_ket_thuc = nk$ngay,
      noi_tru_tu = if (is.na(noi_tru_tu) || str_trim(noi_tru_tu) == "") NA_character_ else gon(noi_tru_tu),
      so_ngay_dieu_tri = so(lay(t, "Tổng số ngày điều trị:\\s*(\\d+)")),
      tinh_trang_ra_vien = lay(t, "\\(10\\) Tình trạng ra viện[ \\t]+(\\d)"),
      cap_cuu = str_detect(t, "\\(11\\) Cấp cứu[ \\t]+X"),
      icd_chinh_bk = lay(t, "\\(17\\) Mã bệnh[ \\t]+([A-Z]\\d{2}(?:\\.\\d{1,2})?)"),
      icd_kem_bk = if (is.na(kem)) NA_character_ else str_replace_all(kem, "[ ,]+", ""),
      co_dich_vu_loc_mau = str_detect(chuan_hoa_chu(t), "than nhan tao|loc mau|tham phan|loc mang bung|ghep than"),
      co_ngay_giuong = str_detect(chuan_hoa_chu(t), "ngay giuong|giuong benh")
    ),
    thuoc = doc_thuoc_bang_ke(t)
  )
}

# ---- 2c. Phiếu kết quả xét nghiệm (để lấy giờ lấy mẫu và đối chiếu) --------
MAU_DON_VI <- "^(mmol/l|µmol/l|μmol/l|umol/l|mg/g|mg/mmol|%|u/l|ui/l|iu/l|µiu/ml|μiu/ml|uiu/ml|miu/l|pmol/l|nmol/l|ng/ml|ng/l|pg/ml|g/l|mg/l|mg/dl|g/dl|t/l|g/l|fl|pg|ml/ph.*|ml/min.*)$"

doc_phieu_xn <- function(text) {
  t <- stri_trans_nfc(text)
  gl <- str_match(t, "Giờ lấy mẫu:\\s*(\\d{2}/\\d{2}/\\d{4})\\s+(\\d{1,2}:\\d{2})")
  dau <- tibble(ma_bn = lay(t, "Mã BN:\\s*(\\d+)"), ma_ho_so = ma_ho_so_cua(t),
                ma_bp = lay(t, "Mã BP:\\s*(\\d{6}-\\d+)"),
                ngay_lay_mau = dmy(gl[1, 2], quiet = TRUE), gio_lay_mau = gl[1, 3],
                khoa_phong_xn = gon(lay(t, "Khoa phòng:\\s*(.+?)(?:\\s{2,}|\\n)")),
                ngay_sinh_xn = dmy(lay(t, "Ngày sinh:\\s*(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE),
                gioi_xn = chuan_hoa_gioi(lay(t, "Giới:\\s*(\\S+)")))
  dong <- str_split(t, "\n")[[1]]
  # chỉ đọc phần bảng kết quả: sau dòng tiêu đề "Tên xét nghiệm", trước chú thích "(*)"
  bd <- which(str_detect(dong, "Tên xét nghiệm"))[1]
  kt <- which(str_detect(dong, "^\\s*\\(\\*\\)"))
  kt <- kt[!is.na(bd) & kt > bd][1]
  if (is.na(bd)) dong <- character() else dong <- dong[(bd + 1):(if (is.na(kt)) length(dong) else kt - 1)]
  kq <- map_dfr(dong, function(l) {
    tok <- str_split(str_trim(l), "\\s{2,}")[[1]]
    if (length(tok) < 2 || !str_detect(tok[1], "^\\d{1,2}\\s+\\S")) return(NULL)
    dv <- tok[str_detect(chuan_hoa_chu(tok), MAU_DON_VI) | str_detect(tolower(tok), MAU_DON_VI)]
    tibble(ten_goc = str_replace(tok[1], "^\\d{1,2}\\s+", ""),
           ket_qua_goc = coalesce(str_extract(tok[2], "^[<>]?=?\\s*[\\d.,]+"), tok[2]),
           don_vi_phieu = if (length(dv)) dv[1] else NA_character_)
  })
  list(dau = dau, kq = if (nrow(kq)) bind_cols(dau[rep(1, nrow(kq)), c("ma_bn", "ma_bp")], kq) else tibble())
}

# ---- 2d. Siêu âm, giấy ra viện / báo tử ------------------------------------
doc_sieu_am <- function(text) {
  t <- stri_trans_nfc(text)
  d <- str_match(t, "(\\d{2}):(\\d{2}),\\s*Ngày (\\d{1,2}) tháng (\\d{1,2}) năm (\\d{4})")
  kl <- str_match(t, regex("(?:KẾT LUẬN|Kết luận):\\s*(.*?)(?:\\n\\s*Vui lòng truy cập|\\n\\s*Bác sĩ|$)", dotall = TRUE))[, 2]
  tibble(ma_bn = lay(t, "Mã bệnh nhân:\\s*(\\d+)"),
         ngay = ngay_vn(d[1, 4], d[1, 5], d[1, 6])$ngay,
         dich_vu = gon(lay(t, "Dịch vụ:[ \\t]*([^\\n]+)")),
         ket_luan = gon(kl))
}

doc_ra_vien_bao_tu <- function(text, loai) {
  t <- stri_trans_nfc(text)
  ngay_ra <- dmy(lay(t, "(?:Ra viện|ra viện)[^\\n]*?(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE)
  tu_vong <- loai == "bao_tu" ||
    str_detect(t, "(Kết quả điều trị|Tình trạng ra viện|Tình trạng người bệnh)[^\\n]*(Tử vong|tử vong|TỬ VONG)")
  ngay_tv <- if (tu_vong) dmy(lay(t, "(?:tử vong|Tử vong|TỬ VONG)[^\\n]*?(\\d{2}/\\d{2}/\\d{4})"), quiet = TRUE) else as.Date(NA)
  tibble(ma_bn = lay(t, "(?:Mã BN|Mã NB|Mã người bệnh|Mã số người bệnh)\\s*:?\\s*(\\d+)"),
         loai_giay = loai, ngay_ra_vien = ngay_ra, tu_vong = tu_vong,
         ngay_tu_vong = if (is.na(ngay_tv)) ngay_ra else ngay_tv)
}

# ---- 2e. Đọc cả một file PDF --------------------------------------------------
# Mã ICD ghi trong các mục "Chẩn đoán ..." của mọi loại phiếu (phiếu xét nghiệm, siêu âm, tờ điều trị...)
icd_trong_chan_doan <- function(t) {
  k <- str_match_all(t, regex("Chẩn đoán[^:\\n]{0,40}:(.{0,600})", dotall = TRUE))[[1]][, 2]
  if (!length(k)) return(character())
  x <- gon(paste(k, collapse = " "))
  unique(c(str_match_all(x, "(?<![A-Z0-9])([A-Z]\\d{2}(?:\\.\\d{1,2})?)\\s*-\\s")[[1]][, 2],
           str_match_all(x, "\\(([A-Z]\\d{2}(?:\\.\\d{1,2})?)\\)")[[1]][, 2]))
}

# Ngày trong phiếu nội trú: ngày kèm giờ (y lệnh, theo dõi) hoặc "ngày .. tháng .. năm ...."
ngay_trong_phieu <- function(t) {
  a <- str_match_all(t, "(\\d{1,2})/(\\d{1,2})/(\\d{4})\\s+\\d{1,2}[:h]\\d{2}|\\d{1,2}[:h]\\d{2}\\s+(\\d{1,2})/(\\d{1,2})/(\\d{4})")[[1]]
  b <- str_match_all(t, "(?i)ngày\\s*(\\d{1,2})\\s*tháng\\s*(\\d{1,2})\\s*năm\\s*(\\d{4})")[[1]]
  d1 <- suppressWarnings(make_date(as.integer(coalesce(a[, 4], a[, 7])), as.integer(coalesce(a[, 3], a[, 6])),
                                   as.integer(coalesce(a[, 2], a[, 5]))))
  d2 <- suppressWarnings(make_date(as.integer(b[, 4]), as.integer(b[, 3]), as.integer(b[, 2])))
  d <- c(d1, d2)
  unique(d[!is.na(d) & d >= as.Date("2005-01-01") & d <= Sys.Date() + 1])
}

doc_mot_pdf <- function(duong_dan) {
  pages <- stri_trans_nfc(pdf_text(duong_dan))
  ma_file <- str_extract(basename(duong_dan), "\\d{6,}")
  mt <- ma_bn_theo_trang(pages, ma_file)
  ph <- tach_phieu(pages, mt$id) %>% mutate(ma_bn_phieu = coalesce(ma_bn_phieu, ma_file))
  f <- basename(duong_dan)
  gan <- function(df, ma_phieu) {             # mã của phiếu ưu tiên hơn mã đọc trong nội dung
    if (!nrow(df)) return(df)
    if (!"ma_bn" %in% names(df)) df$ma_bn <- NA_character_
    mutate(df, ma_bn = coalesce(ma_phieu, ma_bn))
  }

  bk <- ph %>% filter(loai == "bang_ke")
  bk_ds <- map(bk$text, doc_bang_ke)
  bang_ke <- map_dfr(seq_along(bk_ds), ~ mutate(gan(bk_ds[[.x]]$vs, bk$ma_bn_phieu[.x]), trang_dau = bk$trang_dau[.x]))
  thuoc_bk <- map_dfr(seq_along(bk_ds), ~ mutate(gan(bk_ds[[.x]]$thuoc, bk$ma_bn_phieu[.x]), ma_ho_so = bk_ds[[.x]]$vs$ma_ho_so))

  pk <- ph %>% filter(loai == "kham")
  pk_ds <- map(pk$text, doc_phieu_kham)
  phieu_kham <- map_dfr(seq_along(pk_ds), ~ mutate(gan(pk_ds[[.x]]$vs, pk$ma_bn_phieu[.x]),
                                                   trang_dau = pk$trang_dau[.x], stt_pk = .x))
  # gắn mã hồ sơ cho phiếu khám: bảng kê cùng bệnh nhân, cùng ngày, gần nhất theo số trang
  if (nrow(phieu_kham)) {
    phieu_kham$ma_ho_so <- map_chr(seq_len(nrow(phieu_kham)), function(i) {
      if (!nrow(bang_ke)) return(NA_character_)
      ung <- bang_ke %>% filter(ma_bn == phieu_kham$ma_bn[i], ngay_den == phieu_kham$ngay_kham[i])
      if (!nrow(ung)) return(NA_character_)
      ung$ma_ho_so[which.min(abs(ung$trang_dau - phieu_kham$trang_dau[i]))]
    })
  }
  thuoc_pk <- map_dfr(seq_along(pk_ds), function(i) {
    th <- pk_ds[[i]]$thuoc
    if (!nrow(th)) return(NULL)
    mutate(th, stt_pk = i, ma_ho_so = phieu_kham$ma_ho_so[i], ngay = phieu_kham$ngay_kham[i], ma_bn = phieu_kham$ma_bn[i])
  })

  xn <- ph %>% filter(loai == "ket_qua_xn")
  xn_ds <- map(xn$text, doc_phieu_xn)
  xa <- ph %>% filter(loai == "sieu_am")
  rv <- ph %>% filter(loai %in% c("ra_vien", "bao_tu"))

  list(
    file = f,
    phieu = mutate(select(ph, phieu, loai, trang_dau, ma_bn = ma_bn_phieu), file_ba = f),
    phieu_kham = mutate(phieu_kham, file_ba = f),
    bang_ke = mutate(bang_ke, file_ba = f),
    thuoc_pk = thuoc_pk,
    thuoc_bk = thuoc_bk,
    phieu_xn = map_dfr(seq_along(xn_ds), ~ gan(xn_ds[[.x]]$dau, xn$ma_bn_phieu[.x])),
    kq_phieu_xn = map_dfr(seq_along(xn_ds), ~ gan(xn_ds[[.x]]$kq, xn$ma_bn_phieu[.x])),
    sieu_am = map_dfr(seq_len(nrow(xa)), ~ gan(doc_sieu_am(xa$text[.x]), xa$ma_bn_phieu[.x])),
    ra_vien = map_dfr(seq_len(nrow(rv)), ~ gan(doc_ra_vien_bao_tu(rv$text[.x], rv$loai[.x]), rv$ma_bn_phieu[.x])),
    chan_doan_khac = { k <- ph %>% filter(!loai %in% c("kham", "bang_ke"))
      map_dfr(seq_len(nrow(k)), function(j) { ic <- icd_trong_chan_doan(k$text[j])
        if (length(ic)) tibble(ma_bn = k$ma_bn_phieu[j], loai_phieu = k$loai[j], icd = ic) else NULL }) },
    ngay_noi_tru = { k <- ph %>% filter(loai %in% c("noi_tru", "ra_vien"))
      map_dfr(seq_len(nrow(k)), function(j) { d <- ngay_trong_phieu(k$text[j])
        if (length(d)) tibble(ma_bn = k$ma_bn_phieu[j], ngay = d) else NULL }) }
  )
}

# Bỏ file trùng nội dung (cùng mã băm MD5), giữ file đầu tiên
bo_file_trung <- function(files) {
  if (!length(files)) return(files)
  h <- unname(tools::md5sum(files))
  files[!duplicated(h)]
}

# Khuôn cột cho các bảng (để bảng rỗng vẫn có đủ cột)
.c <- character(); .d <- as.Date(character()); .n <- numeric(); .l <- logical(); .i <- integer()
MAU_BANG <- list(
  phieu = list(phieu = .i, loai = .c, trang_dau = .i, ma_bn = .c, file_ba = .c),
  phieu_kham = list(ma_bn = .c, ngay_sinh = .d, gioi = .c, ngay_kham = .d, gio_den = .c, ly_do_kham = .c,
                    qua_trinh_benh_ly = .c, tien_su_ban_than = .c, ha_tam_thu = .n, ha_tam_truong = .n, mach = .n,
                    can_nang = .n, chieu_cao = .n, ngay_hen_tai_kham = .d, icd_chinh_pk = .c, icd_kem_pk = .c,
                    trang_dau = .i, stt_pk = .i, ma_ho_so = .c, file_ba = .c),
  bang_ke = list(ma_bn = .c, ma_ho_so = .c, tieu_de_bang_ke = .c, khoa = .c, ngay_sinh_bk = .d, gioi_bk = .c,
                 ngay_den = .d, gio_den_bk = .c, ngay_ket_thuc = .d, noi_tru_tu = .c, so_ngay_dieu_tri = .n,
                 tinh_trang_ra_vien = .c, cap_cuu = .l, icd_chinh_bk = .c, icd_kem_bk = .c,
                 co_dich_vu_loc_mau = .l, co_ngay_giuong = .l, trang_dau = .i, file_ba = .c),
  thuoc_pk = list(ten_thuoc = .c, so_luong = .n, don_vi = .c, nguon = .c, cach_dung = .c, stt_pk = .i,
                  ma_ho_so = .c, ngay = .d, ma_bn = .c),
  thuoc_bk = list(ten_thuoc = .c, don_vi = .c, so_luong = .n, ma_ho_so = .c, ma_bn = .c),
  phieu_xn = list(ma_bn = .c, ma_ho_so = .c, ma_bp = .c, ngay_lay_mau = .d, gio_lay_mau = .c, khoa_phong_xn = .c,
                  ngay_sinh_xn = .d, gioi_xn = .c),
  kq_phieu_xn = list(ma_bn = .c, ma_bp = .c, ten_goc = .c, ket_qua_goc = .c, don_vi_phieu = .c),
  sieu_am = list(ma_bn = .c, ngay = .d, dich_vu = .c, ket_luan = .c),
  ra_vien = list(ma_bn = .c, loai_giay = .c, ngay_ra_vien = .d, tu_vong = .l, ngay_tu_vong = .d),
  chan_doan_khac = list(ma_bn = .c, loai_phieu = .c, icd = .c),
  ngay_noi_tru = list(ma_bn = .c, ngay = .d),
  loi = list(file = .c, loai = .c, chi_tiet = .c)
)

dam_bao_cot <- function(df, khuon) {
  if (is.null(df) || !ncol(df)) df <- tibble(.rows = 0)
  n <- nrow(df)
  for (k in names(khuon)) if (!k %in% names(df)) df[[k]] <- rep(khuon[[k]][NA_integer_], length.out = n)
  as_tibble(df)
}

min_an_toan <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)
max_an_toan <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)

doc_tat_ca_benh_an <- function(thu_muc) {
  files <- bo_file_trung(list.files(thu_muc, pattern = "\\.pdf$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE))
  loi <- list(); kq <- list()
  for (i in seq_along(files)) {
    if (i %% 100 == 0) message("  ... đã đọc ", i, "/", length(files), " file bệnh án")
    r <- tryCatch(doc_mot_pdf(files[i]), error = function(e) {
      loi[[length(loi) + 1]] <<- tibble(file = basename(files[i]), loai = "doc_pdf", chi_tiet = conditionMessage(e)); NULL })
    if (!is.null(r)) kq[[length(kq) + 1]] <- r
  }
  gop <- function(ten) dam_bao_cot(bind_rows(map(kq, ten)), MAU_BANG[[ten]])
  list(phieu = gop("phieu"), phieu_kham = gop("phieu_kham"), bang_ke = gop("bang_ke"),
       thuoc_pk = gop("thuoc_pk"), thuoc_bk = gop("thuoc_bk"), phieu_xn = gop("phieu_xn"),
       kq_phieu_xn = gop("kq_phieu_xn"), sieu_am = gop("sieu_am"), ra_vien = gop("ra_vien"),
       chan_doan_khac = gop("chan_doan_khac"), ngay_noi_tru = gop("ngay_noi_tru"),
       loi = dam_bao_cot(bind_rows(loi), MAU_BANG$loi), so_file = length(files))
}

# -----------------------------------------------------------------------------
# 3. CHỈ SỐ THẬN
# -----------------------------------------------------------------------------

# CKD-EPI 2021, chỉ creatinin, không hệ số chủng tộc. scr: µmol/L; gioi: "nam"/"nu"
egfr_ckdepi_2021 <- function(scr_umol, tuoi, gioi) {
  scr <- scr_umol / 88.4
  nu <- gioi == "nu"
  k <- ifelse(nu, 0.7, 0.9); a <- ifelse(nu, -0.241, -0.302)
  out <- 142 * pmin(scr / k, 1)^a * pmax(scr / k, 1)^(-1.200) * 0.9938^tuoi * ifelse(nu, 1.012, 1)
  out[is.na(gioi) | is.na(tuoi) | tuoi < 18] <- NA
  round(out, 1)
}

# CKD-EPI 2021 creatinin + cystatin C. scys: mg/L
egfr_ckdepi_2021_cr_cys <- function(scr_umol, scys, tuoi, gioi) {
  scr <- scr_umol / 88.4
  nu <- gioi == "nu"
  k <- ifelse(nu, 0.7, 0.9); a <- ifelse(nu, -0.219, -0.144)
  out <- 135 * pmin(scr / k, 1)^a * pmax(scr / k, 1)^(-0.544) *
    pmin(scys / 0.8, 1)^(-0.323) * pmax(scys / 0.8, 1)^(-0.778) *
    0.9961^tuoi * ifelse(nu, 0.963, 1)
  out[is.na(gioi) | is.na(tuoi) | tuoi < 18] <- NA
  round(out, 1)
}

# Quy tắc "bất thường kéo dài" (KDIGO: > 3 tháng).
# cho_phep_xen = FALSE: hai lần bất thường cách nhau >= khoang ngày, không có lần bình thường xen giữa
# cho_phep_xen = TRUE : chỉ cần hai lần bất thường cách nhau >= khoang ngày
xac_nhan_keo_dai <- function(ngay, bat_thuong, khoang = 90, cho_phep_xen = FALSE) {
  rong <- list(ngay_bat_thuong_dau = as.Date(NA), ngay_khoi_phat = as.Date(NA), ngay_xac_nhan = as.Date(NA))
  ok <- !is.na(ngay) & !is.na(bat_thuong)
  ngay <- ngay[ok]; bt <- bat_thuong[ok]
  if (!length(bt) || !any(bt)) return(rong)
  o <- order(ngay); ngay <- ngay[o]; bt <- bt[o]
  rong$ngay_bat_thuong_dau <- ngay[which(bt)[1]]
  if (cho_phep_xen) {
    ab <- ngay[bt]
    j <- which(as.numeric(ab - ab[1]) >= khoang)[1]
    if (!is.na(j)) { rong$ngay_khoi_phat <- ab[1]; rong$ngay_xac_nhan <- ab[j] }
  } else {
    chuoi <- cumsum(c(TRUE, diff(bt) != 0))
    for (r in unique(chuoi[bt])) {
      d <- ngay[chuoi == r]
      j <- which(as.numeric(d - d[1]) >= khoang)[1]
      if (!is.na(j)) { rong$ngay_khoi_phat <- d[1]; rong$ngay_xac_nhan <- d[j]; break }
    }
  }
  rong
}

# -----------------------------------------------------------------------------
# 4. PHÂN NHÓM THUỐC
# -----------------------------------------------------------------------------
gan_nhom_thuoc <- function(thuoc, bang_thuoc) {
  if (!nrow(thuoc)) return(mutate(thuoc, nhom = character()))
  ten <- chuan_hoa_chu(thuoc$ten_thuoc)
  nhom <- map(ten, function(t) {
    k <- bang_thuoc$nhom[str_detect(t, regex(bang_thuoc$mau_regex))]
    if (length(k)) k else "khac"
  })
  thuoc %>% mutate(nhom = nhom) %>% unnest(nhom)
}

# -----------------------------------------------------------------------------
# 5. GHÉP, LÀM SẠCH, BIẾN CỐ, ẨN DANH - hàm chính
# -----------------------------------------------------------------------------

MA_KRT <- "^(Z49|Z99\\.2|Z94\\.0|T86\\.1)"   # lọc máu, phụ thuộc lọc máu, ghép thận
MA_DTD <- "^E1[0-4]"

chay_pipeline <- function(CH) {
  # giá trị mặc định cho các tùy chọn mới (khi dùng file cấu hình cũ)
  mac_dinh <- list(tieu_chi_dtd = c("icd", "thuoc", "hba1c"),
                   nguong_xn_cap_tinh = c(crp = 10, procalcitonin = 0.5, troponin = 52, nt_probnp = 900),
                   thuoc_xac_dinh_dtd = c("metformin", "sulfonylurea", "dpp4i", "insulin", "tzd", "acarbose"),
                   xet_nghiem_goi_y_cap_tinh = c("troponin", "crp", "procalcitonin", "nt_probnp", "khi_mau", "cum",
                                                 "lactat", "dengue_ns1"),
                   nhom_moi_mac = "egfr")
  for (k in names(mac_dinh)) if (is.null(CH[[k]])) CH[[k]] <- mac_dinh[[k]]
  if (!CH$nhom_moi_mac %in% c("egfr", "kdigo")) stop('nhom_moi_mac phải là "egfr" hoặc "kdigo"')
  dir.create(CH$thu_muc_dau_ra, showWarnings = FALSE, recursive = TRUE)
  dir.create(CH$thu_muc_khoa, showWarnings = FALSE, recursive = TRUE)
  set.seed(CH$hat_giong)
  bang_xn <- read_csv(CH$bang_anh_xa_xet_nghiem, show_col_types = FALSE, col_types = cols(.default = "c")) %>%
    mutate(thu_tu = as.integer(thu_tu), min_hop_ly = so(min_hop_ly), max_hop_ly = so(max_hop_ly))
  bang_thuoc <- read_csv(CH$bang_nhom_thuoc, show_col_types = FALSE)
  qc <- list(); them_qc <- function(df) if (!is.null(df) && nrow(df)) qc[[length(qc) + 1]] <<- df

  # ---- Đọc ------------------------------------------------------------------
  message("[1/7] Đọc file xét nghiệm ...")
  XN <- doc_tat_ca_xet_nghiem(CH$thu_muc_xet_nghiem, bang_xn)
  message("      ", XN$so_file, " file, ", nrow(XN$xn), " kết quả")
  message("[2/7] Đọc file bệnh án PDF ...")
  BA <- doc_tat_ca_benh_an(CH$thu_muc_benh_an)
  message("      ", BA$so_file, " file, ", nrow(BA$phieu_kham), " phiếu khám, ", nrow(BA$bang_ke), " bảng kê")
  loi_file <- bind_rows(XN$loi, BA$loi)

  # ---- Nhân khẩu ------------------------------------------------------------
  message("[3/7] Nhân khẩu học, lượt khám, chẩn đoán, thuốc ...")
  nk_dai <- bind_rows(
    select(BA$phieu_kham, ma_bn, ngay_sinh, gioi),
    transmute(BA$bang_ke, ma_bn, ngay_sinh = ngay_sinh_bk, gioi = gioi_bk),
    transmute(BA$phieu_xn, ma_bn, ngay_sinh = ngay_sinh_xn, gioi = gioi_xn))
  nhan_khau <- nk_dai %>% group_by(ma_bn) %>%
    summarise(ngay_sinh = as.Date(mode_chu(as.character(ngay_sinh))),
              gioi = mode_chu(gioi),
              so_ngay_sinh_khac = n_distinct(ngay_sinh, na.rm = TRUE),
              so_gioi_khac = n_distinct(gioi, na.rm = TRUE), .groups = "drop")
  # dự phòng: tuổi / giới / ngày sinh trong file xuất từ hệ thống xét nghiệm (cho bệnh nhân không có bệnh án)
  f_nk_lis <- file.path(CH$thu_muc_xet_nghiem, "_nhan_khau_he_thong_xn.csv")
  nk_lis <- if (file.exists(f_nk_lis)) read_csv(f_nk_lis, col_types = cols(ma_bn = "c", ma_bp = "c", ngay = "D", tuoi = "d",
                                                 gioi = "c", ngay_sinh = "D", khoa = "c")) else
    tibble(ma_bn = character(), ma_bp = character(), ngay = as.Date(character()), tuoi = numeric(), gioi = character(),
           ngay_sinh = as.Date(character()), khoa = character())
  if (!"ma_bp" %in% names(nk_lis)) nk_lis$ma_bp <- NA_character_
  du_phong <- nk_lis %>% group_by(ma_bn) %>%
    summarise(ns_lis = as.Date(mode_chu(as.character(ngay_sinh))),
              ns_tu_tuoi = { x <- ngay - round((tuoi + 0.5) * 365.25); if (all(is.na(x))) as.Date(NA) else median(x, na.rm = TRUE) },
              gioi_lis = mode_chu(gioi), .groups = "drop")
  nhan_khau <- nhan_khau %>% full_join(du_phong, by = "ma_bn") %>%
    mutate(nguon_nhan_khau = case_when(!is.na(ngay_sinh) ~ "benh_an", !is.na(ns_lis) ~ "file_xn_ngay_sinh",
                                       !is.na(ns_tu_tuoi) ~ "file_xn_uoc_tu_tuoi", TRUE ~ NA_character_),
           ngay_sinh = coalesce(ngay_sinh, ns_lis, ns_tu_tuoi), gioi = coalesce(gioi, gioi_lis),
           so_ngay_sinh_khac = coalesce(so_ngay_sinh_khac, 0L), so_gioi_khac = coalesce(so_gioi_khac, 0L)) %>%
    select(-ns_lis, -ns_tu_tuoi, -gioi_lis)
  them_qc(nhan_khau %>% filter(so_ngay_sinh_khac > 1 | so_gioi_khac > 1) %>%
            transmute(ma_bn, van_de = "ngay_sinh_hoac_gioi_khong_nhat_quan",
                      chi_tiet = paste0(so_ngay_sinh_khac, " ngày sinh, ", so_gioi_khac, " giới")))

  # ---- Lượt khám ------------------------------------------------------------
  pk <- BA$phieu_kham %>% distinct(ma_bn, ngay_kham, gio_den, .keep_all = TRUE) %>%
    mutate(ma_ho_so = coalesce(ma_ho_so, paste0("pk_", file_ba, "_", stt_pk))) %>%
    distinct(ma_bn, ma_ho_so, .keep_all = TRUE)
  BA$thuoc_pk <- BA$thuoc_pk %>% distinct(ma_bn, ma_ho_so, ngay, ten_thuoc, so_luong, nguon, .keep_all = TRUE)
  BA$thuoc_bk <- BA$thuoc_bk %>% distinct(ma_bn, ma_ho_so, ten_thuoc, so_luong, .keep_all = TRUE)
  BA$sieu_am <- BA$sieu_am %>% distinct()
  BA$ra_vien <- BA$ra_vien %>% distinct()
  bk <- BA$bang_ke %>% filter(!is.na(ma_ho_so)) %>% distinct(ma_bn, ma_ho_so, .keep_all = TRUE)
  luot <- full_join(select(pk, -trang_dau, -ngay_sinh, -gioi, -file_ba),
                    select(bk, -trang_dau, -ngay_sinh_bk, -gioi_bk, -file_ba),
                    by = c("ma_bn", "ma_ho_so")) %>%
    mutate(ngay_kham = coalesce(ngay_kham, ngay_den),
           gio_den = coalesce(gio_den, gio_den_bk),
           icd_chinh = coalesce(icd_chinh_bk, icd_chinh_pk),
           icd_tat_ca = map2_chr(paste(icd_chinh_bk, icd_kem_bk, sep = ";"),
                                 paste(icd_chinh_pk, icd_kem_pk, sep = ";"), function(a, b) {
             x <- unique(str_split(paste(a, b, sep = ";"), ";")[[1]])
             paste(sort(x[x != "" & x != "NA"]), collapse = ";") }),
           noi_tru = !is.na(noi_tru_tu) | coalesce(so_ngay_dieu_tri, 1) > 1 | coalesce(co_ngay_giuong, FALSE) |
             str_detect(coalesce(tieu_de_bang_ke, ""), "NỘI TRÚ"),
           cap_cuu = coalesce(cap_cuu, FALSE) | str_detect(chuan_hoa_chu(coalesce(khoa, "")), "cap cuu"),
           loai_luot = case_when(
             noi_tru ~ "noi_tru", cap_cuu ~ "cap_cuu",
             str_detect(chuan_hoa_chu(coalesce(ly_do_kham, "")), "tai kham|dinh ky|linh thuoc|man tinh") ~ "dinh_ky",
             TRUE ~ "khac")) %>%
    filter(!is.na(ngay_kham)) %>%
    group_by(ma_bn) %>%
    mutate(chieu_cao_trung_vi = median(chieu_cao, na.rm = TRUE),
           bmi = round(can_nang / (chieu_cao_trung_vi / 100)^2, 1)) %>%
    arrange(ngay_kham, gio_den, .by_group = TRUE) %>%
    mutate(ngay_kham_ke_tiep = lead(ngay_kham),
           tre_hen_ngay = as.numeric(ngay_kham_ke_tiep - ngay_hen_tai_kham)) %>%
    ungroup()
  them_qc(luot %>% group_by(ma_bn) %>%
            filter(!is.na(chieu_cao)) %>%
            summarise(cc = paste(sort(unique(chieu_cao)), collapse = "/"),
                      lech = max(chieu_cao) - min(chieu_cao), .groups = "drop") %>%
            filter(is.finite(lech), lech > 5) %>%
            transmute(ma_bn, van_de = "chieu_cao_dao_dong_tren_5cm", chi_tiet = paste(cc, "cm")))

  chan_doan <- luot %>% select(ma_bn, ma_ho_so, ngay_kham, icd_chinh, icd_tat_ca) %>%
    mutate(icd = str_split(icd_tat_ca, ";")) %>% unnest(icd) %>% filter(icd != "") %>%
    mutate(la_benh_chinh = icd == icd_chinh) %>% select(-icd_tat_ca, -icd_chinh)

  # ---- Thuốc ----------------------------------------------------------------
  tu_dien <- BA$thuoc_pk %>%
    transmute(khoa_tk = chuan_hoa_chu(str_replace(ten_thuoc, "\\s*\\(.*$", "")), ten_day_du = ten_thuoc) %>%
    distinct(khoa_tk, .keep_all = TRUE)
  co_thuoc_pk <- unique(BA$thuoc_pk$ma_ho_so)
  thuoc_bu <- BA$thuoc_bk %>% filter(!ma_ho_so %in% co_thuoc_pk) %>%
    mutate(khoa_tk = chuan_hoa_chu(ten_thuoc)) %>% left_join(tu_dien, by = "khoa_tk") %>%
    transmute(ma_bn, ma_ho_so, ten_thuoc = coalesce(ten_day_du, ten_thuoc), so_luong, don_vi,
              nguon = "bang_ke", cach_dung = NA_character_)
  thuoc <- bind_rows(select(BA$thuoc_pk, ma_bn, ma_ho_so, ten_thuoc, so_luong, don_vi, nguon, cach_dung), thuoc_bu) %>%
    left_join(select(luot, ma_bn, ma_ho_so, ngay_kham), by = c("ma_bn", "ma_ho_so")) %>%
    gan_nhom_thuoc(bang_thuoc)

  # ---- Xét nghiệm: giờ lấy mẫu, đối chiếu với phiếu PDF, ghép lượt khám -----
  message("[4/7] Làm sạch xét nghiệm, đối chiếu với phiếu kết quả trong PDF ...")
  pxn <- BA$phieu_xn %>% filter(!is.na(ma_bp)) %>% distinct(ma_bn, ma_bp, .keep_all = TRUE) %>%
    select(ma_bn, ma_bp, ngay_lay_mau, gio_lay_mau, khoa_phong_xn)
  ngay_lis <- nk_lis %>% filter(!is.na(ma_bp), !is.na(ngay)) %>% distinct(ma_bn, ma_bp, .keep_all = TRUE) %>%
    select(ma_bn, ma_bp, ngay_lis = ngay)
  xn <- XN$xn %>% left_join(pxn, by = c("ma_bn", "ma_bp")) %>% left_join(ngay_lis, by = c("ma_bn", "ma_bp")) %>%
    mutate(ngay_ma_bp = ngay_mau, ngay_mau = coalesce(ngay_lay_mau, ngay_lis, ngay_ma_bp))
  them_qc(xn %>% filter(!is.na(ngay_lis), !is.na(ngay_ma_bp), abs(as.numeric(ngay_lis - ngay_ma_bp)) > 1) %>%
            distinct(ma_bn, ma_bp, ngay_lis, ngay_ma_bp) %>%
            transmute(ma_bn, van_de = "ngay_trong_file_he_thong_xn_khac_ma_benh_pham", chi_tiet = paste(ngay_ma_bp, "vs", ngay_lis)))
  them_qc(xn %>% filter(!is.na(ngay_lay_mau), ngay_lay_mau != ngay_ma_bp) %>% distinct(ma_bn, ma_bp, ngay_lay_mau, ngay_ma_bp) %>%
            transmute(ma_bn, van_de = "ngay_tren_phieu_khac_ma_benh_pham", chi_tiet = paste(ngay_ma_bp, "vs", ngay_lay_mau)))
  them_qc(xn %>% filter(is.na(ngay_mau)) %>% distinct(ma_bn, ma_bp) %>%
            transmute(ma_bn, van_de = "khong_suy_duoc_ngay_tu_ma_benh_pham", chi_tiet = ma_bp))
  if (nrow(BA$kq_phieu_xn)) {
    doi_chieu <- BA$kq_phieu_xn %>% mutate(ma_chuan = anh_xa_ten_xn(ten_goc, bang_xn), gt_pdf = so(ket_qua_goc)) %>%
      filter(!is.na(ma_chuan), !is.na(gt_pdf)) %>% distinct(ma_bn, ma_bp, ma_chuan, gt_pdf) %>%
      filter(!ma_chuan %in% c("khi_mau", "pt_khac", "aptt_khac", "cbc_khac", "cum", "nhom_mau")) %>%   # mã gộp nhiều chỉ số
      inner_join(xn %>% filter(!is.na(gia_tri)) %>% distinct(ma_bn, ma_bp, ma_chuan, gia_tri), by = c("ma_bn", "ma_bp", "ma_chuan"),
                 relationship = "many-to-many") %>%
      group_by(ma_bn, ma_bp, ma_chuan, gt_pdf) %>%
      summarise(khop = any(abs(gt_pdf - gia_tri) <= 1e-6 * pmax(1, abs(gt_pdf))),
                gia_tri = paste(unique(gia_tri), collapse = "/"), .groups = "drop")
    them_qc(doi_chieu %>% filter(!khop) %>%
              transmute(ma_bn, van_de = "gia_tri_xlsx_khac_phieu_pdf", chi_tiet = paste(ma_bp, ma_chuan, gia_tri, "vs", gt_pdf)))
    so_cap_doi_chieu <- nrow(doi_chieu)
  } else so_cap_doi_chieu <- 0
  them_qc(xn %>% filter(co_ngoai_khoang) %>%
            transmute(ma_bn, van_de = "gia_tri_ngoai_khoang_hop_ly", chi_tiet = paste(ngay_mau, ma_chuan, ket_qua_goc)))
  them_qc(xn %>% filter(!is.na(co_doi_don_vi)) %>%
            transmute(ma_bn, van_de = "da_doi_don_vi", chi_tiet = paste(ngay_mau, ma_chuan, ket_qua_goc, co_doi_don_vi)))

  # ghép mỗi ngày lấy mẫu với lượt khám gần nhất trong ± so_ngay_khop_luot
  ngay_mau_df <- xn %>% distinct(ma_bn, ngay_mau) %>% filter(!is.na(ngay_mau))
  khop <- ngay_mau_df %>% left_join(select(luot, ma_bn, ma_ho_so, ngay_kham, loai_luot), by = "ma_bn",
                                    relationship = "many-to-many") %>%
    mutate(lech = abs(as.numeric(ngay_mau - ngay_kham))) %>%
    filter(!is.na(lech), lech <= CH$so_ngay_khop_luot) %>%
    group_by(ma_bn, ngay_mau) %>% slice_min(lech, n = 1, with_ties = FALSE) %>% ungroup() %>%
    select(ma_bn, ngay_mau, ma_ho_so_khop = ma_ho_so, loai_luot_khop = loai_luot)
  # xét nghiệm gợi ý cấp tính: có trong nguong_xn_cap_tinh → chỉ tính khi giá trị vượt ngưỡng; còn lại → tính khi được chỉ định
  ng <- CH$nguong_xn_cap_tinh
  dau_hieu_cap <- xn %>% filter(ma_chuan %in% CH$xet_nghiem_goi_y_cap_tinh) %>%
    filter(!ma_chuan %in% names(ng) | coalesce(gia_tri > unname(ng[ma_chuan]), FALSE)) %>%
    distinct(ma_bn, ngay_mau) %>% mutate(co_xn_cap = TRUE)
  khoa_xn <- xn %>% filter(!is.na(khoa_phong_xn)) %>% distinct(ma_bn, ngay_mau, khoa_phong_xn) %>%
    group_by(ma_bn, ngay_mau) %>% summarise(khoa_ngoai_kkb = any(!str_detect(chuan_hoa_chu(khoa_phong_xn), MAU_KHOA_NGOAI_TRU)), .groups = "drop")
  khoa_lis <- nk_lis %>% filter(!is.na(khoa), !is.na(ma_bp)) %>% distinct(ma_bn, ma_bp, khoa) %>%
    inner_join(distinct(xn, ma_bn, ma_bp, ngay_mau), by = c("ma_bn", "ma_bp"), relationship = "many-to-many") %>%
    group_by(ma_bn, ngay_mau) %>%
    summarise(khoa_lis_ngoai_kkb = any(!str_detect(chuan_hoa_chu(khoa), MAU_KHOA_NGOAI_TRU)), .groups = "drop")
  dem_khoa <- bind_rows(xn %>% filter(!is.na(khoa_phong_xn)) %>% distinct(ma_bn, ngay_mau, khoa = khoa_phong_xn) %>% mutate(nguon = "phieu_xn_pdf"),
                        nk_lis %>% filter(!is.na(khoa), !is.na(ma_bp)) %>% distinct(ma_bn, ma_bp, khoa) %>%
                          inner_join(distinct(xn, ma_bn, ma_bp, ngay_mau), by = c("ma_bn", "ma_bp"), relationship = "many-to-many") %>%
                          distinct(ma_bn, ngay_mau, khoa) %>% mutate(nguon = "he_thong_xn")) %>%
    mutate(khoa = str_squish(khoa)) %>% count(nguon, khoa, name = "so_ngay_lay_mau", sort = TRUE) %>%
    mutate(tinh_la_ngoai_tru = str_detect(chuan_hoa_chu(khoa), MAU_KHOA_NGOAI_TRU))
  khoa_xn <- full_join(khoa_xn, khoa_lis, by = c("ma_bn", "ngay_mau")) %>%
    mutate(khoa_ngoai_kkb = coalesce(khoa_ngoai_kkb, FALSE) | coalesce(khoa_lis_ngoai_kkb, FALSE)) %>%
    select(-khoa_lis_ngoai_kkb)
  # các đợt nội trú / cấp cứu: từ bảng kê (ngày vào – ngày ra) và từ ngày ghi trên phiếu nội trú
  dot_bk <- luot %>% filter(loai_luot %in% c("noi_tru", "cap_cuu")) %>%
    transmute(ma_bn, bat_dau = ngay_kham, ket_thuc = pmax(coalesce(ngay_ket_thuc, ngay_kham), ngay_kham))
  dot_phieu <- BA$ngay_noi_tru %>% distinct(ma_bn, ngay) %>% arrange(ma_bn, ngay) %>% group_by(ma_bn) %>%
    mutate(dot = cumsum(c(TRUE, diff(as.numeric(ngay)) > 3))) %>% group_by(ma_bn, dot) %>%
    summarise(bat_dau = min_an_toan(ngay), ket_thuc = max_an_toan(ngay), .groups = "drop") %>% select(-dot)
  dot_noi_tru <- bind_rows(dot_bk, dot_phieu)
  trong_dot <- ngay_mau_df %>% select(ma_bn, ngay_mau) %>%
    inner_join(dot_noi_tru, by = "ma_bn", relationship = "many-to-many") %>%
    filter(ngay_mau >= bat_dau - 1, ngay_mau <= ket_thuc + 1) %>% distinct(ma_bn, ngay_mau) %>% mutate(trong_dot_noi_tru = TRUE)
  ngay_mau_df <- ngay_mau_df %>% left_join(khop, by = c("ma_bn", "ngay_mau")) %>%
    left_join(dau_hieu_cap, by = c("ma_bn", "ngay_mau")) %>% left_join(khoa_xn, by = c("ma_bn", "ngay_mau")) %>%
    left_join(trong_dot, by = c("ma_bn", "ngay_mau")) %>%
    mutate(khop_luot_kham = !is.na(ma_ho_so_khop),
           nghi_cap_tinh = coalesce(loai_luot_khop %in% c("noi_tru", "cap_cuu"), FALSE) |
             coalesce(co_xn_cap, FALSE) | coalesce(khoa_ngoai_kkb, FALSE) | coalesce(trong_dot_noi_tru, FALSE),
           ly_do_nghi_cap = pmap_chr(list(loai_luot_khop, co_xn_cap, khoa_ngoai_kkb, trong_dot_noi_tru), function(a, b, c, d) {
             r <- c(if (!is.na(a) && a %in% c("noi_tru", "cap_cuu")) paste0("luot_", a),
                    if (isTRUE(b)) "co_xn_tham_kham_cap", if (isTRUE(c)) "khoa_khac_kham_benh",
                    if (isTRUE(d)) "trong_dot_noi_tru")
             if (length(r)) paste(r, collapse = ";") else NA_character_ })) %>%
    select(ma_bn, ngay_mau, ma_ho_so_khop, khop_luot_kham, nghi_cap_tinh, ly_do_nghi_cap)

  them_qc(ngay_mau_df %>% filter(!khop_luot_kham) %>% semi_join(distinct(luot, ma_bn), by = "ma_bn") %>%
            group_by(ma_bn) %>% summarise(n = n(), ds = paste(format(sort(ngay_mau)), collapse = ", "), .groups = "drop") %>%
            transmute(ma_bn, van_de = "ngay_xet_nghiem_khong_co_luot_kham_trong_pdf",
                      chi_tiet = paste0(n, " ngày: ", ds)))

  # ---- Bảng chỉ số theo ngày, eGFR ------------------------------------------
  message("[5/7] Tính eGFR (CKD-EPI 2021) và xác định biến cố ...")
  ma_rong <- c("creat_mau", "cystatin_c", "acr", "upcr", "creat_nieu", "hba1c", "glucose", "cholesterol", "ldl",
               "ldl_uoc_tinh", "hdl", "triglycerid", "ure", "acid_uric", "albumin_mau", "natri", "kali", "hgb", "egfr_bv")
  xn_ngay <- xn %>% filter(ma_chuan %in% ma_rong, !is.na(gia_tri), !is.na(ngay_mau), !co_ngoai_khoang) %>%
    arrange(ma_bn, ngay_mau, gio_lay_mau, ma_bp)
  them_qc(xn_ngay %>% group_by(ma_bn, ngay_mau, ma_chuan) %>% filter(n_distinct(gia_tri) > 1) %>%
            summarise(chi_tiet = paste(ma_chuan[1], ngay_mau[1], paste(unique(gia_tri), collapse = "/")), .groups = "drop") %>%
            transmute(ma_bn, van_de = "nhieu_gia_tri_cung_ngay_lay_lan_dau", chi_tiet))
  rong <- xn_ngay %>% group_by(ma_bn, ngay_mau, ma_chuan) %>% summarise(gia_tri = first(gia_tri), .groups = "drop") %>%
    pivot_wider(names_from = ma_chuan, values_from = gia_tri)
  for (v in setdiff(ma_rong, names(rong))) rong[[v]] <- NA_real_
  chi_so <- rong %>% left_join(select(nhan_khau, ma_bn, ngay_sinh, gioi), by = "ma_bn") %>%
    left_join(ngay_mau_df, by = c("ma_bn", "ngay_mau")) %>%
    mutate(tuoi = round(as.numeric(ngay_mau - ngay_sinh) / 365.25, 2),
           egfr = egfr_ckdepi_2021(creat_mau, tuoi, gioi),
           egfr_cr_cys = egfr_ckdepi_2021_cr_cys(creat_mau, cystatin_c, tuoi, gioi),
           egfr_duoi_nguong = egfr < CH$nguong_egfr,
           acr_tren_nguong = acr >= CH$nguong_acr,
           dung_cho_bien_co = !(CH$bo_do_cap_tinh_khi_xac_dinh_bien_co & coalesce(nghi_cap_tinh, FALSE))) %>%
    arrange(ma_bn, ngay_mau)
  them_qc(chi_so %>% filter(!is.na(creat_mau), is.na(egfr)) %>% distinct(ma_bn) %>%
            transmute(ma_bn, van_de = "co_creatinin_nhung_thieu_tuoi_hoac_gioi", chi_tiet = "không tính được eGFR"))

  # ---- Bệnh nhân: t0, tiêu chí chọn, biến cố ---------------------------------
  ds_bn <- tibble(ma_bn = sort(unique(c(XN$xn$ma_bn, BA$phieu$ma_bn)))) %>% filter(!is.na(ma_bn))
  co_xlsx <- unique(XN$xn$ma_bn); co_pdf <- unique(BA$phieu$ma_bn)
  # Đái tháo đường: mã E10–E14 ở lượt khám hoặc ở mục chẩn đoán của bất kỳ phiếu nào; thuốc hạ đường huyết; HbA1c
  icd_moi_nguon <- bind_rows(transmute(chan_doan, ma_bn, icd, ngay = ngay_kham),
                             transmute(BA$chan_doan_khac, ma_bn, icd, ngay = as.Date(NA)))
  dtd <- icd_moi_nguon %>% group_by(ma_bn) %>%
    summarise(dtd_theo_icd = any(str_detect(icd, MA_DTD)),
              loai_dtd = mode_chu(str_extract(icd[str_detect(icd, MA_DTD)], "^E1[0-4]")),
              ngay_dtd_dau = min_an_toan(ngay[str_detect(icd, MA_DTD)]), .groups = "drop") %>%
    full_join(thuoc %>% filter(nhom %in% CH$thuoc_xac_dinh_dtd) %>% distinct(ma_bn) %>% mutate(dtd_theo_thuoc = TRUE), by = "ma_bn") %>%
    full_join(xn %>% filter(ma_chuan == "hba1c", gia_tri >= 6.5) %>% group_by(ma_bn) %>%
                summarise(dtd_theo_hba1c = n_distinct(ngay_mau) >= 2, .groups = "drop"), by = "ma_bn") %>%
    mutate(across(c(dtd_theo_icd, dtd_theo_thuoc, dtd_theo_hba1c), ~ coalesce(.x, FALSE)))
  dtd$co_dtd <- Reduce(`|`, lapply(paste0("dtd_theo_", CH$tieu_chi_dtd), function(v) dtd[[v]]), FALSE)
  krt <- bind_rows(
    chan_doan %>% filter(str_detect(icd, MA_KRT)) %>% transmute(ma_bn, ngay = ngay_kham),
    luot %>% filter(coalesce(co_dich_vu_loc_mau, FALSE)) %>% transmute(ma_bn, ngay = ngay_kham)) %>%
    group_by(ma_bn) %>% summarise(ngay_krt_dau = min_an_toan(ngay), .groups = "drop")
  tv <- BA$ra_vien %>% filter(tu_vong) %>% group_by(ma_bn) %>% summarise(ngay_tu_vong = min_an_toan(ngay_tu_vong), .groups = "drop")
  ngay_cuoi <- bind_rows(transmute(chi_so, ma_bn, ngay = ngay_mau), transmute(luot, ma_bn, ngay = ngay_kham)) %>%
    group_by(ma_bn) %>% summarise(ngay_dau_du_lieu = min_an_toan(ngay), ngay_cuoi_theo_doi = max_an_toan(ngay), .groups = "drop")

  chi_so_bc <- chi_so %>% filter(dung_cho_bien_co)
  eg <- chi_so_bc %>% filter(!is.na(egfr))
  t0_df <- if (CH$dinh_nghia_t0 == "luot_dtd_dau_tien") {
    dtd %>% transmute(ma_bn, ngay_t0 = ngay_dtd_dau)
  } else if (CH$dinh_nghia_t0 == "egfr_va_acr_dau_tien") {
    # ngày đầu tiên có eGFR mà trong ± cua_so_t0_ngay có ACR -> biết được tình trạng CKD tại t0
    ac <- chi_so_bc %>% filter(!is.na(acr)) %>% select(ma_bn, ngay_acr = ngay_mau)
    eg %>% select(ma_bn, ngay_mau) %>% inner_join(ac, by = "ma_bn", relationship = "many-to-many") %>%
      filter(abs(as.numeric(ngay_mau - ngay_acr)) <= CH$cua_so_t0_ngay) %>%
      group_by(ma_bn) %>% summarise(ngay_t0 = min(ngay_mau), .groups = "drop")
  } else {
    eg %>% group_by(ma_bn) %>% summarise(ngay_t0 = min(ngay_mau), .groups = "drop")
  }
  gan_nhat <- function(df, bien, cua_so) {
    df %>% filter(!is.na(.data[[bien]])) %>% inner_join(t0_df, by = "ma_bn") %>%
      mutate(lech = abs(as.numeric(ngay_mau - ngay_t0))) %>% filter(lech <= cua_so) %>%
      group_by(ma_bn) %>% slice_min(lech, n = 1, with_ties = FALSE) %>% ungroup() %>%
      transmute(ma_bn, !!paste0(bien, "_t0") := .data[[bien]], !!paste0("ngay_", bien, "_t0") := ngay_mau)
  }
  bn <- ds_bn %>%
    mutate(co_file_xet_nghiem = ma_bn %in% co_xlsx, co_file_benh_an = ma_bn %in% co_pdf) %>%
    left_join(nhan_khau %>% select(ma_bn, ngay_sinh, gioi, nguon_nhan_khau), by = "ma_bn") %>%
    left_join(dtd, by = "ma_bn") %>% left_join(t0_df, by = "ma_bn") %>%
    left_join(gan_nhat(chi_so_bc, "egfr", CH$cua_so_t0_ngay), by = "ma_bn") %>%
    left_join(gan_nhat(chi_so_bc, "acr", CH$cua_so_t0_ngay), by = "ma_bn") %>%
    left_join(gan_nhat(chi_so_bc, "hba1c", CH$cua_so_t0_ngay), by = "ma_bn") %>%
    left_join(krt, by = "ma_bn") %>% left_join(tv, by = "ma_bn") %>% left_join(ngay_cuoi, by = "ma_bn") %>%
    left_join(eg %>% count(ma_bn, name = "so_lan_egfr"), by = "ma_bn") %>%
    left_join(chi_so_bc %>% filter(!is.na(acr)) %>% count(ma_bn, name = "so_lan_acr"), by = "ma_bn") %>%
    left_join(luot %>% count(ma_bn, name = "so_luot_kham"), by = "ma_bn") %>%
    mutate(co_dtd = coalesce(co_dtd, FALSE), across(starts_with("dtd_theo_"), ~ coalesce(.x, FALSE)), so_lan_egfr = coalesce(so_lan_egfr, 0L), so_lan_acr = coalesce(so_lan_acr, 0L),
           tuoi_t0 = round(as.numeric(ngay_t0 - ngay_sinh) / 365.25, 1),
           krt_truoc_t0 = !is.na(ngay_krt_dau) & !is.na(ngay_t0) & ngay_krt_dau <= ngay_t0,
           ckd_luc_t0 = case_when(
             is.na(egfr_t0) ~ NA_character_,
             egfr_t0 < CH$nguong_egfr | coalesce(acr_t0 >= CH$nguong_acr, FALSE) ~ "co",
             !is.na(acr_t0) ~ "khong",
             TRUE ~ "chua_ro"),
           theo_doi_nam = round(as.numeric(ngay_cuoi_theo_doi - ngay_t0) / 365.25, 2))

  # biến cố theo từng bệnh nhân
  bien_co <- map_dfr(split(chi_so_bc, chi_so_bc$ma_bn), function(d) {
    id <- d$ma_bn[1]
    t0 <- bn$ngay_t0[bn$ma_bn == id]; e0 <- bn$egfr_t0[bn$ma_bn == id]
    if (length(t0) && !is.na(t0)) d <- d[d$ngay_mau >= t0, , drop = FALSE]   # chỉ xét từ t0 trở đi
    k <- CH$khoang_xac_nhan_ngay
    eA <- xac_nhan_keo_dai(d$ngay_mau, d$egfr_duoi_nguong, k, FALSE)
    eB <- xac_nhan_keo_dai(d$ngay_mau, d$egfr_duoi_nguong, k, TRUE)
    aA <- xac_nhan_keo_dai(d$ngay_mau, d$acr_tren_nguong, k, FALSE)
    aB <- xac_nhan_keo_dai(d$ngay_mau, d$acr_tren_nguong, k, TRUE)
    sau <- if (length(t0) && !is.na(t0)) rep(TRUE, nrow(d)) else rep(FALSE, nrow(d))
    g40 <- if (length(e0) && !is.na(e0))
      xac_nhan_keo_dai(d$ngay_mau[sau], d$egfr[sau] <= (1 - CH$ty_le_giam_egfr) * e0, CH$khoang_xac_nhan_giam_ngay, FALSE)
      else xac_nhan_keo_dai(as.Date(character()), logical())
    s15 <- xac_nhan_keo_dai(d$ngay_mau, d$egfr < 15, k, FALSE)
    tibble(ma_bn = id,
           egfr_bat_thuong_dau = eA$ngay_bat_thuong_dau, egfr_khoi_phat_A = eA$ngay_khoi_phat, egfr_xac_nhan_A = eA$ngay_xac_nhan,
           egfr_khoi_phat_B = eB$ngay_khoi_phat, egfr_xac_nhan_B = eB$ngay_xac_nhan,
           acr_bat_thuong_dau = aA$ngay_bat_thuong_dau, acr_khoi_phat_A = aA$ngay_khoi_phat, acr_xac_nhan_A = aA$ngay_xac_nhan,
           acr_khoi_phat_B = aB$ngay_khoi_phat, acr_xac_nhan_B = aB$ngay_xac_nhan,
           giam_egfr_xac_nhan = g40$ngay_xac_nhan, egfr_duoi_15_xac_nhan = s15$ngay_xac_nhan)
  })
  min_ngay <- function(...) { x <- pmin(..., na.rm = TRUE); x }
  if (!nrow(bien_co)) bien_co <- tibble(ma_bn = character())
  bn <- bn %>% left_join(bien_co, by = "ma_bn") %>%
    mutate(ckd_xac_nhan_A = min_ngay(egfr_xac_nhan_A, acr_xac_nhan_A),
           ckd_xac_nhan_B = min_ngay(egfr_xac_nhan_B, acr_xac_nhan_B),
           suy_than_hoac_krt = min_ngay(egfr_duoi_15_xac_nhan, ngay_krt_dau))

  # ---- Tiêu chí chọn mẫu và sơ đồ loại trừ ----------------------------------
  bn <- bn %>% mutate(
    b1_co_ca_hai_file = co_file_xet_nghiem & co_file_benh_an,
    b2_co_dtd = b1_co_ca_hai_file & co_dtd,
    b3_co_egfr = b2_co_dtd & !is.na(ngay_t0),
    b4_du_tuoi = b3_co_egfr & coalesce(tuoi_t0 >= CH$tuoi_toi_thieu, FALSE),
    b5_chua_krt = b4_du_tuoi & !krt_truoc_t0,
    b6_du_so_lan_egfr = b5_chua_krt & so_lan_egfr >= CH$so_lan_egfr_toi_thieu,
    nhom_phan_tich_doc = b6_du_so_lan_egfr,
    nhom_tien_luong_moi_mac = nhom_phan_tich_doc &
      (if (CH$nhom_moi_mac == "egfr") coalesce(egfr_t0 >= CH$nguong_egfr, FALSE) else coalesce(ckd_luc_t0 == "khong", FALSE)))
  ds_buoc <- c(b1_co_ca_hai_file = "Có cả file xét nghiệm và file bệnh án",
            b2_co_dtd = paste0("Có đái tháo đường (tiêu chí: ", paste(CH$tieu_chi_dtd, collapse = " hoặc "), ")"),
            b3_co_egfr = switch(CH$dinh_nghia_t0,
                                egfr_va_acr_dau_tien = paste0("Có eGFR kèm ACR trong ± ", CH$cua_so_t0_ngay, " ngày (xác định được t0)"),
                                luot_dtd_dau_tien = "Có lượt khám mang mã E10–E14 (xác định được t0)",
                                "Có ít nhất một eGFR tính được (xác định được t0)"),
            b4_du_tuoi = paste0("Tuổi tại t0 ≥ ", CH$tuoi_toi_thieu),
            b5_chua_krt = "Chưa lọc máu / ghép thận trước hoặc tại t0",
            b6_du_so_lan_egfr = paste0("Có ≥ ", CH$so_lan_egfr_toi_thieu, " lần đo eGFR → NHÓM PHÂN TÍCH DỌC"),
            nhom_tien_luong_moi_mac = if (CH$nhom_moi_mac == "egfr")
              paste0("eGFR tại t0 ≥ ", CH$nguong_egfr, " → NHÓM TIÊN LƯỢNG MỚI MẮC (biến cố: eGFR < ", CH$nguong_egfr, " kéo dài)") else
              "Không có CKD tại t0 (eGFR ≥ ngưỡng và ACR < ngưỡng) → NHÓM TIÊN LƯỢNG MỚI MẮC (biến cố: CKD theo KDIGO)")
  con <- c(nrow(bn), map_int(names(ds_buoc), ~ sum(bn[[.x]], na.rm = TRUE)))
  so_do <- tibble(buoc = 0:length(ds_buoc), tieu_chi = c("Tất cả bệnh nhân có ít nhất một file", unname(ds_buoc)),
                  con_lai = con, bi_loai = c(NA, -diff(con)))
  so_do$ghi_chu <- NA_character_
  mm <- bn %>% filter(nhom_tien_luong_moi_mac)
  bc <- if (CH$nhom_moi_mac == "egfr") c(A = sum(!is.na(mm$egfr_xac_nhan_A)), B = sum(!is.na(mm$egfr_xac_nhan_B))) else
    c(A = sum(!is.na(mm$ckd_xac_nhan_A)), B = sum(!is.na(mm$ckd_xac_nhan_B)))
  so_do$ghi_chu[nrow(so_do)] <- paste0("Số biến cố trong nhóm mới mắc: quy tắc A = ", bc["A"], ", quy tắc B = ", bc["B"],
                                       ". CKD tại t0 (KDIGO) trong nhóm dọc: ", sum(bn$nhom_phan_tich_doc & bn$ckd_luc_t0 %in% "co"),
                                       " có, ", sum(bn$nhom_phan_tich_doc & bn$ckd_luc_t0 %in% "khong"), " không, ",
                                       sum(bn$nhom_phan_tich_doc & bn$ckd_luc_t0 %in% "chua_ro"), " chưa rõ (thiếu ACR)")

  # ---- Ẩn danh --------------------------------------------------------------
  message("[6/7] Ẩn danh và xuất dữ liệu ...")
  # Dùng lại khóa cũ nếu có, để mã nghiên cứu không đổi khi chạy lại hoặc bổ sung bệnh nhân
  file_khoa <- file.path(CH$thu_muc_khoa, "khoa_lien_ket.csv")
  khoa_cu <- if (file.exists(file_khoa)) read_csv(file_khoa, col_types = cols(ma_bn = "c", ma_nc = "c", dich_ngay = "i")) else
    tibble(ma_bn = character(), ma_nc = character(), dich_ngay = integer())
  moi <- setdiff(bn$ma_bn, khoa_cu$ma_bn)
  so_cu <- suppressWarnings(max(c(0L, as.integer(str_extract(khoa_cu$ma_nc, "\\d+"))), na.rm = TRUE))
  # Thứ tự mã nghiên cứu được sinh bằng bộ sinh số ngẫu nhiên an toàn của hệ điều hành (gói openssl), không
  # phụ thuộc hạt giống công khai, nên không thể tái tạo bảng nối từ mã nguồn và danh sách mã bệnh viện.
  # Bảng nối chỉ được lưu trong thư mục khóa (không chia sẻ). Không có openssl thì dùng hạt giống ngẫu nhiên
  # theo thời gian, rồi trả lại trạng thái bộ sinh số cũ để các bước khác vẫn tái lập được.
  hoan_vi <- if (!length(moi)) integer() else if (requireNamespace("openssl", quietly = TRUE)) {
    order(openssl::rand_num(length(moi)))
  } else { cu_rng <- .Random.seed; set.seed(NULL); h <- sample(length(moi)); assign(".Random.seed", cu_rng, envir = .GlobalEnv); h }
  khoa <- bind_rows(khoa_cu, tibble(
    ma_bn = moi, ma_nc = sprintf("NC%05d", so_cu + hoan_vi),
    dich_ngay = if (CH$dich_ngay) sample(c(-CH$bien_do_dich_ngay:-1, 1:CH$bien_do_dich_ngay), length(moi), replace = TRUE) else 0L))
  if (!CH$dich_ngay) khoa$dich_ngay <- 0L
  if (CH$dich_ngay && any(khoa$dich_ngay == 0L)) {
    k0 <- khoa$dich_ngay == 0L
    khoa$dich_ngay[k0] <- sample(c(-CH$bien_do_dich_ngay:-1, 1:CH$bien_do_dich_ngay), sum(k0), replace = TRUE)
  }
  ma_luot <- luot %>% arrange(ma_bn, ngay_kham, gio_den) %>% group_by(ma_bn) %>%
    mutate(ma_luot = sprintf("L%03d", row_number())) %>% ungroup() %>% select(ma_bn, ma_ho_so, ma_luot)
  ma_mau <- xn %>% distinct(ma_bn, ma_bp, ngay_mau) %>% arrange(ma_bn, ngay_mau, ma_bp) %>% group_by(ma_bn) %>%
    mutate(ma_mau = sprintf("M%03d", row_number())) %>% ungroup() %>% select(ma_bn, ma_bp, ma_mau)
  an_danh <- function(df) {
    if (!nrow(df)) return(df)
    df <- df %>% left_join(khoa, by = "ma_bn")
    if ("ma_ho_so" %in% names(df)) df <- df %>% left_join(ma_luot, by = c("ma_bn", "ma_ho_so")) %>% select(-ma_ho_so)
    if ("ma_ho_so_khop" %in% names(df)) df <- df %>% left_join(rename(ma_luot, ma_ho_so_khop = ma_ho_so, ma_luot_khop = ma_luot),
                                                               by = c("ma_bn", "ma_ho_so_khop")) %>% select(-ma_ho_so_khop)
    if ("ma_bp" %in% names(df)) df <- df %>% left_join(ma_mau, by = c("ma_bn", "ma_bp")) %>% select(-ma_bp)
    cot_ngay <- names(df)[map_lgl(df, ~ inherits(.x, "Date"))]
    for (c in cot_ngay) df[[c]] <- df[[c]] + df$dich_ngay
    df %>% select(-ma_bn, -dich_ngay, -any_of(c("ngay_sinh", "file_ba", "file_xn", "sheet"))) %>% relocate(ma_nc)
  }
  van_ban <- c("qua_trinh_benh_ly", "tien_su_ban_than", "ly_do_kham", "ket_luan")
  bo_vb <- function(df) if (CH$giu_van_ban_tu_do) df else select(df, -any_of(van_ban))

  out <- list()
  out$benh_nhan <- bn %>% mutate(nam_sinh = year(ngay_sinh)) %>% an_danh() %>% relocate(nam_sinh, gioi, .after = ma_nc)
  out$chi_so_theo_ngay <- chi_so %>% an_danh() %>%
    left_join(select(out$benh_nhan, ma_nc, ngay_t0), by = "ma_nc") %>%
    mutate(t_nam = round(as.numeric(ngay_mau - ngay_t0) / 365.25, 3)) %>% select(-ngay_t0) %>%
    relocate(ma_nc, ngay_mau, t_nam, tuoi, gioi, creat_mau, egfr, acr, egfr_duoi_nguong, acr_tren_nguong, nghi_cap_tinh)
  out$du_lieu_phan_tich_doc <- out$chi_so_theo_ngay %>%
    semi_join(filter(out$benh_nhan, nhom_phan_tich_doc), by = "ma_nc") %>% filter(!is.na(egfr) | !is.na(acr))
  out$xet_nghiem_dai <- xn %>%
    mutate(ket_qua_goc = if_else(is.na(ma_chuan) & is.na(gia_tri), NA_character_, ket_qua_goc)) %>%  # chữ tự do của cột lạ có thể là thông tin cá nhân
    select(ma_bn, ma_bp, ngay_mau, gio_lay_mau, ma_chuan, ten_goc, ket_qua_goc, gia_tri,
           kiem_duyet, don_vi, co_doi_don_vi, co_ngoai_khoang) %>% an_danh()
  out$luot_kham <- luot %>% select(ma_bn, ma_ho_so, ngay_kham, gio_den, loai_luot, ly_do_kham, qua_trinh_benh_ly, tien_su_ban_than,
                                   cap_cuu, noi_tru, khoa, tinh_trang_ra_vien, ha_tam_thu, ha_tam_truong, mach, can_nang,
                                   chieu_cao, chieu_cao_trung_vi, bmi, icd_chinh, icd_tat_ca, ngay_hen_tai_kham,
                                   ngay_kham_ke_tiep, tre_hen_ngay) %>% an_danh() %>% bo_vb() %>% relocate(ma_nc, ma_luot)
  out$chan_doan <- chan_doan %>% an_danh() %>% relocate(ma_nc, ma_luot)
  out$thuoc <- thuoc %>% an_danh() %>% relocate(ma_nc, ma_luot, ngay_kham, nhom)
  out$sieu_am <- BA$sieu_am %>% an_danh() %>% bo_vb()
  out$so_do_loc <- so_do
  out$kiem_tra_chat_luong <- bind_rows(qc) %>% an_danh() %>% arrange(van_de, ma_nc)
  out$khoa_chi_dinh_xet_nghiem <- dem_khoa
  out$xet_nghiem_chua_anh_xa <- XN$xn %>% filter(is.na(ma_chuan)) %>% count(ten_goc, name = "so_ket_qua", sort = TRUE)
  out$tom_tat_qc <- tibble(
    chi_tieu = c("Số file xét nghiệm", "Số file bệnh án", "Số bệnh nhân", "Số kết quả xét nghiệm",
                 "Số cặp giá trị xlsx–phiếu PDF đã đối chiếu", "Số ngày lấy mẫu", "... trong đó khớp được với lượt khám trong PDF",
                 "... trong đó nghi bối cảnh cấp tính", "Số lượt khám đọc được từ PDF", "Số file lỗi khi đọc"),
    gia_tri = c(XN$so_file, BA$so_file, nrow(bn), nrow(XN$xn), so_cap_doi_chieu, nrow(ngay_mau_df),
                sum(ngay_mau_df$khop_luot_kham), sum(ngay_mau_df$nghi_cap_tinh), nrow(luot), nrow(loi_file)))

  for (nm in names(out)) ghi_csv(out[[nm]], file.path(CH$thu_muc_dau_ra, paste0(nm, ".csv")))
  if (CH$ghi_them_excel && requireNamespace("writexl", quietly = TRUE))
    writexl::write_xlsx(out, file.path(CH$thu_muc_dau_ra, "tat_ca_bang.xlsx"))
  # khóa liên kết và lỗi đọc file (chứa mã bệnh nhân thật) để riêng
  ghi_csv(khoa, file.path(CH$thu_muc_khoa, "khoa_lien_ket.csv"))
  ghi_csv(loi_file, file.path(CH$thu_muc_khoa, "loi_doc_file.csv"))

  message("[7/7] Xong. Kết quả ở: ", normalizePath(CH$thu_muc_dau_ra))
  print(so_do, n = Inf)
  message(so_do$ghi_chu[nrow(so_do)])
  invisible(out)
}
