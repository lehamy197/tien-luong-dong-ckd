# =============================================================================
# phan_tich.R — BƯỚC 2: PHÂN TÍCH THỐNG KÊ
# Chạy SAU chay_nhanh.R (hoặc chay_pipeline.R). Mở file này trong RStudio rồi bấm Source.
# Dữ liệu không đổi thì chỉ cần chạy lại file này, KHÔNG phải chạy lại chay_nhanh.R.
# Đầu vào : thư mục ket_qua/ (dữ liệu đã ẩn danh)
# Đầu ra  : thư mục ket_qua_phan_tich/
#   bang_1 … bang_10 (.csv), ket_qua_phan_tich.xlsx, hinh_1 … hinh_7 (.png),
#   tom_tat_phan_tich.txt và gui_cho_claude.txt (chỉ có số tổng hợp — gửi được),
#   du_bao_chi_tiet.csv (mức bệnh nhân, mã NC — chỉ để bạn tự xem, KHÔNG gửi).
#
# Ký hiệu thống nhất với luận văn (Chương 2–3):
#   c = ngưỡng eGFR; ℓ = độ dài xác nhận; s = mốc dự báo; w = độ dài cửa sổ (s, s + w].
#   pi      = π_i(s, w)     = P(T* ≤ s+w | T* > s, dữ liệu đến s)  — Định lý 2.2, công thức đóng
#   pi_obs  = π_i^obs(s, w) = P(T_obs ∈ (s, s+w] | dữ liệu đến s, lịch đo thực tế) — Monte Carlo
#   pi_khong_dk = phiên bản cũ, không điều kiện T* > s (Nhận xét "phiên bản không điều kiện") — chỉ để so sánh
#
# Nội dung:
#   1. Bảng 1 — đặc điểm nền
#   2. Biến cố quan sát T_obs (quy tắc A và B): số ca, tỷ suất, Kaplan–Meier
#   3. Mô hình hỗn hợp tuyến tính M1, M2, M2s, M3; kiểm định độ cong và tương quan chuỗi
#   4. Dự báo động (kiểm định chéo theo bệnh nhân): eGFR, π, π^obs; AUC, Brier, O/E
#   5. Cox khám phá + kiểm định Schoenfeld (giả định tỷ lệ nguy cơ)
#   6. Kiểm tra giả thiết: Q–Q phần dư và hệ số ngẫu nhiên; lịch khám có phụ thuộc eGFR vừa đo?
#   7. Phân tích độ nhạy (6 phân tích của mục 3.8.2, thêm quy tắc B có giới hạn cửa sổ)
#   8. Khoảng tin cậy cho π và cho số biến cố kỳ vọng (phương pháp delta; trước đây ở khoang_tin_cay_pi.R)
#   9. Các con số bổ sung theo nhận xét của người hướng dẫn
#
# PHIÊN BẢN 2 (tháng 12/2026) — thay đổi theo nhận xét của người hướng dẫn:
#   - Mô hình dự báo được khớp trên NHÓM PHÂN TÍCH DỌC (không chọn theo eGFR đo tại t0), rồi dự báo
#     cho nhóm mới mắc. Khớp trên nhóm mới mắc (cách cũ) vẫn được tính để so sánh, tên "M2_mm".
#   - π tính theo dạng tử số trực tiếp: Φ2(z(s), −z(s+w); −r) / Φ2(z(0), z(s); r) — ổn định về số.
#   - Đánh giá từng mốc riêng, trên toàn bộ tập nguy cơ tại s: tỷ lệ biến cố quan sát ước lượng bằng
#     Kaplan–Meier; điểm Brier, IPA và AUC phụ thuộc thời gian theo trọng số IPCW; khoảng tin cậy
#     bootstrap theo bệnh nhân. Không gộp các mốc (các cửa sổ chồng nhau). Cách đánh giá cũ trên người
#     "biết tình trạng" vẫn được in ra để so sánh, có ghi rõ là bị chệch.
#   - Thêm: kiểm tra (G3) bằng spline và hệ số t² ngẫu nhiên; quy tắc B có giới hạn 365 ngày; biến cố
#     phụ; số lần khớp hội tụ kém; khoảng tin cậy cho chênh lệch RMSE; mẫu số thuốc; làm tròn huyết áp;
#     số cặp Excel–PDF sai khác; hình quỹ đạo dạng tổng hợp và hình ví dụ trên người bệnh giả lập.
# =============================================================================

if (!isTRUE(getOption("ckd.giu_thu_muc"))) local({
  f <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
  if (is.na(f) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p) && basename(p) == "phan_tich.R") f <- p
  }
  if (!is.na(f)) setwd(dirname(f))
})
CHAY_RIENG <- !isTRUE(getOption("ckd.trong_chay_nhanh"))   # TRUE khi bạn Source riêng file này

# ---------------------------- CẤU HÌNH ---------------------------------------
PT <- list(
  thu_muc_vao   = "ket_qua",
  thu_muc_ra    = "ket_qua_phan_tich",
  nguong_egfr   = 60,             # c: ngưỡng định nghĩa biến cố (mL/phút/1,73 m²)
  nguong_acr    = 30,             # ngưỡng ACR (mg/g) cho định nghĩa KDIGO đầy đủ
  khoang_xac_nhan_ngay = 90,      # ℓ: "kéo dài trên 3 tháng" (phải giống chay_pipeline.R)
  moc_s         = c(0, 0.5, 1),   # các mốc dự báo s (năm kể từ t0)
  khoang_du_bao = 1,              # w: dự báo cho cửa sổ (s, s + w] năm
  so_phan_cv    = 10,             # số phần kiểm định chéo (theo bệnh nhân)
  so_mo_phong   = 500,            # R: số lần rút Monte Carlo cho π^obs
  so_bootstrap  = 1000,           # khoảng tin cậy của AUC
  cua_so_dong_bien_ngay = 365,    # BMI, huyết áp, thuốc, bệnh kèm: lấy trong ± số ngày này quanh t0
  # --- phân tích độ nhạy ---
  chay_do_nhay  = TRUE,
  khoang_xac_nhan_do_nhay = c(60, 90, 120),   # ℓ thay thế (ngày)
  cua_so_acr_do_nhay      = c(90, 180),       # ACR nền trong ± số ngày này (định nghĩa KDIGO đầy đủ)
  cua_so_dong_bien_do_nhay = 90,              # đồng biến trong ± 90 ngày thay vì ± 365
  xn_cap_tinh_chat = c("crp", "procalcitonin", "troponin", "nt_probnp"),  # định nghĩa cấp tính "chặt"
  tieu_de_hinh  = FALSE,          # FALSE: hình không có tiêu đề (để chèn vào luận văn, chú thích viết trong LaTeX)
  cua_so_toi_da_B_ngay = 365,     # quy tắc B có giới hạn: hai lần bất thường cách nhau từ ℓ đến số ngày này
  hat_giong     = 2026
)
# -----------------------------------------------------------------------------

goi <- c("dplyr", "tidyr", "readr", "purrr", "stringr", "nlme", "survival", "mvtnorm", "writexl")
da_cai <- function(p) nzchar(system.file(package = p))
thieu_goi <- goi[!vapply(goi, da_cai, logical(1))]
if (length(thieu_goi)) {
  message("Cài gói còn thiếu: ", paste(thieu_goi, collapse = ", "))
  if (.Platform$OS.type == "windows") install.packages(thieu_goi, type = "binary") else install.packages(thieu_goi)
  con_thieu <- goi[!vapply(goi, da_cai, logical(1))]
  if (length(con_thieu)) stop("Chưa cài được gói: ", paste(con_thieu, collapse = ", "),
                              ". Hãy Restart R rồi chạy: install.packages(c(\"", paste(con_thieu, collapse = "\", \""), "\"))")
}
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(purrr); library(stringr)
})
dir.create(PT$thu_muc_ra, showWarnings = FALSE, recursive = TRUE)
set.seed(PT$hat_giong)
C0 <- PT$nguong_egfr          # c
w  <- PT$khoang_du_bao        # w
L_XN <- PT$khoang_xac_nhan_ngay
W_DB <- PT$cua_so_dong_bien_ngay

# ---- tiện ích ----------------------------------------------------------------
doc <- function(f) {
  p <- file.path(PT$thu_muc_vao, f)
  if (!file.exists(p)) stop("Không thấy ", p, ". Hãy chạy chay_nhanh.R trước.")
  read_csv(p, show_col_types = FALSE, guess_max = 100000, progress = FALSE)
}
la_dung <- function(x) x %in% c(TRUE, "TRUE")
f1 <- function(x, k = 1) ifelse(is.na(x), "—", formatC(x, format = "f", digits = k))
mo_ta_so <- function(x, k = 1) { x <- x[!is.na(x)]; if (!length(x)) return("—")
  paste0(f1(median(x), k), " [", f1(quantile(x, .25), k), "–", f1(quantile(x, .75), k), "]") }
mo_ta_nhi <- function(x) { n <- sum(la_dung(x)); paste0(n, " (", f1(100 * n / max(1, length(x))), "%)") }
auc <- function(p, y) {
  ok <- !is.na(p) & !is.na(y); p <- p[ok]; y <- as.logical(y[ok])
  n1 <- sum(y); n0 <- sum(!y); if (!n1 || !n0) return(NA_real_)
  r <- rank(p); (sum(r[y]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
auc_ci <- function(p, y, B = PT$so_bootstrap) {
  a <- auc(p, y); if (is.na(a)) return(c(a, NA, NA))
  ok <- !is.na(p) & !is.na(y); p <- p[ok]; y <- y[ok]
  bs <- replicate(B, { i <- sample(length(p), replace = TRUE); auc(p[i], y[i]) })
  c(a, quantile(bs, c(.025, .975), na.rm = TRUE, names = FALSE))
}
# Quy tắc xác nhận (Định nghĩa "quy tắc xác nhận" ở Chương 2; giống xac_nhan_keo_dai() trong ham_xu_ly.R).
# t: thời điểm (ngày, đã sắp xếp); bt: bất thường (logic). Trả về thời điểm xác nhận (ngày) hoặc NA.
xac_nhan <- function(t, bt, k = L_XN, cho_phep_xen = FALSE, toi_da = Inf) {
  if (!any(bt)) return(NA_real_)
  if (cho_phep_xen && is.finite(toi_da)) {   # quy tắc B có giới hạn: lần bất thường đầu tiên t_j có một lần bất thường t_i trước nó với k <= t_j - t_i <= toi_da
    a <- t[bt]; for (j in seq_along(a)) if (any(a[j] - a[seq_len(j - 1)] >= k & a[j] - a[seq_len(j - 1)] <= toi_da)) return(a[j])
    return(NA_real_)
  }
  if (cho_phep_xen) { a <- t[bt]; j <- which(a - a[1] >= k)[1]; return(if (is.na(j)) NA_real_ else a[j]) }
  chuoi <- cumsum(c(TRUE, diff(bt) != 0))
  for (r in unique(chuoi[bt])) { d <- t[chuoi == r]; j <- which(d - d[1] >= k)[1]; if (!is.na(j)) return(d[j]) }
  NA_real_
}
# biến cố từ một chuỗi đo (t tính bằng năm): trả về tA, tB (năm), thời điểm bất thường đầu, t cuối
bien_co_tu_chuoi <- function(d, k = L_XN) {
  d %>% arrange(ma_nc, t) %>% group_by(ma_nc) %>% summarise(
    tA = xac_nhan(round(t * 365.25), egfr < C0, k, FALSE) / 365.25,
    tB = xac_nhan(round(t * 365.25), egfr < C0, k, TRUE) / 365.25,
    t_bt_dau = if (any(egfr < C0)) min(t[egfr < C0]) else NA_real_,
    t_cuoi = max(t), so_do = n(), .groups = "drop") %>%
    mutate(bcA = !is.na(tA), bcB = !is.na(tB), tgA = ifelse(bcA, tA, t_cuoi), tgB = ifelse(bcB, tB, t_cuoi))
}
km <- function(tg, bc, moc = c(1, 2)) {
  ok <- !is.na(tg) & tg > 0
  if (sum(ok) < 2 || !any(bc[ok])) return(rep("0,0% (—)", length(moc)))
  f <- survival::survfit(survival::Surv(tg[ok], bc[ok]) ~ 1)
  s <- summary(f, times = moc, extend = TRUE)
  paste0(f1(100 * (1 - s$surv)), "% (", f1(100 * (1 - s$upper)), "–", f1(100 * (1 - s$lower)), ")")
}
ty_suat <- function(tg, bc) { nn <- sum(tg[tg > 0], na.rm = TRUE); if (nn <= 0) NA_real_ else 100 * sum(bc[tg > 0]) / nn }

# ---- 1. dữ liệu --------------------------------------------------------------
message("[1/10] Đọc dữ liệu ...")
bn <- doc("benh_nhan.csv"); cs <- doc("chi_so_theo_ngay.csv")
lk <- tryCatch(doc("luot_kham.csv"), error = function(e) tibble(ma_nc = character(), ngay_kham = as.Date(character())))
th <- tryCatch(doc("thuoc.csv"), error = function(e) tibble(ma_nc = character(), ngay_kham = as.Date(character()), nhom = character()))
cd <- tryCatch(doc("chan_doan.csv"), error = function(e) tibble(ma_nc = character(), ngay_kham = as.Date(character()), icd = character()))
xnd <- tryCatch(doc("xet_nghiem_dai.csv") %>% select(ma_nc, ngay_mau, ma_chuan),
                error = function(e) NULL)    # chỉ cần cho định nghĩa cấp tính "chặt" (độ nhạy)

bn <- bn %>% mutate(ngay_t0 = as.Date(ngay_t0), nu = as.integer(gioi %in% "nu"),
                    tuoi_c = (tuoi_t0 - 65) / 10)
ids_doc <- bn$ma_nc[la_dung(bn$nhom_phan_tich_doc)]
ids_mm  <- bn$ma_nc[la_dung(bn$nhom_tien_luong_moi_mac)]
if (length(ids_mm) < 20) stop("Nhóm tiên lượng mới mắc chỉ có ", length(ids_mm), " người — quá ít để phân tích.")

# chuỗi eGFR từ t0 trở đi; loc = điều kiện chọn lần đo (mặc định: ngoài bối cảnh cấp tính)
lam_chuoi <- function(loc = la_dung(cs$dung_cho_bien_co)) {
  cs[loc, ] %>% filter(!is.na(egfr), !is.na(t_nam), t_nam >= -1e-9) %>%
    transmute(ma_nc, t = pmax(t_nam, 0), egfr) %>%
    group_by(ma_nc, t) %>% summarise(egfr = mean(egfr), .groups = "drop") %>%
    inner_join(select(bn, ma_nc, tuoi_c, nu, tuoi_t0, egfr_t0), by = "ma_nc") %>% arrange(ma_nc, t)
}
dl <- lam_chuoi()

# đồng biến nền (trong ± cửa sổ quanh t0): BMI, huyết áp (lượt khám gần t0 nhất), thuốc, bệnh kèm
gan_t0 <- function(df, bien, cua_so = W_DB) {
  if (!bien %in% names(df)) return(tibble(ma_nc = character(), !!bien := numeric()))
  df %>% filter(!is.na(.data[[bien]])) %>% inner_join(select(bn, ma_nc, ngay_t0), by = "ma_nc") %>%
    mutate(lech = abs(as.numeric(as.Date(ngay_kham) - ngay_t0))) %>% filter(lech <= cua_so) %>%
    group_by(ma_nc) %>% slice_min(lech, n = 1, with_ties = FALSE) %>% ungroup() %>% select(ma_nc, all_of(bien))
}
lech_t0 <- function(df) df %>% inner_join(select(bn, ma_nc, ngay_t0), by = "ma_nc") %>%
  mutate(lech = as.numeric(as.Date(ngay_kham) - ngay_t0))
NHOM_THUOC <- c("acei", "arb", "arni", "sglt2i", "glp1ra", "metformin", "insulin", "sulfonylurea", "dpp4i", "statin")
thuoc_quanh <- function(cua_so) {
  x <- lech_t0(th) %>% filter(abs(lech) <= cua_so) %>%
    distinct(ma_nc, nhom) %>% mutate(co = TRUE) %>% pivot_wider(names_from = nhom, values_from = co, values_fill = FALSE)
  if (!"ma_nc" %in% names(x)) x <- tibble(ma_nc = character())
  for (v in NHOM_THUOC) if (!v %in% names(x)) x[[v]] <- logical(nrow(x))
  x %>% select(ma_nc, all_of(NHOM_THUOC))
}
benh_kem <- lech_t0(cd) %>% filter(is.na(lech) | lech <= W_DB) %>% group_by(ma_nc) %>%
  summarise(tang_huyet_ap = any(str_detect(icd, "^I1[0-5]")),
            benh_tim_mach = any(str_detect(icd, "^(I2[0-5]|I50|I6[0-9]|I70)")), .groups = "drop")
phu <- tibble(ma_nc = bn$ma_nc) %>%
  mutate(luot_quanh_t0 = ma_nc %in% lech_t0(lk)$ma_nc[abs(lech_t0(lk)$lech) <= W_DB],
         thuoc_quanh_t0 = ma_nc %in% lech_t0(th)$ma_nc[abs(lech_t0(th)$lech) <= W_DB],
         co_don_thuoc_bat_ky = ma_nc %in% th$ma_nc,
         metformin_bat_ky = ma_nc %in% th$ma_nc[th$nhom %in% "metformin"])
bn <- bn %>% left_join(gan_t0(lk, "bmi"), by = "ma_nc") %>% left_join(gan_t0(lk, "ha_tam_thu"), by = "ma_nc") %>%
  left_join(thuoc_quanh(W_DB), by = "ma_nc") %>% left_join(benh_kem, by = "ma_nc") %>% left_join(phu, by = "ma_nc") %>%
  mutate(across(c(all_of(NHOM_THUOC), tang_huyet_ap, benh_tim_mach), ~ coalesce(.x, FALSE)),
         uc_raas = acei | arb | arni)

# biến cố quan sát (đã tính trong chay_pipeline.R từ t0 trở đi) và thời gian theo dõi đến lần đo eGFR cuối
t_cuoi <- dl %>% group_by(ma_nc) %>% summarise(t_cuoi = max(t), so_do = n(),
                                                  khoang_cach_thang = if (n() > 1) median(diff(t)) * 12 else NA_real_, .groups = "drop")
bn <- bn %>% left_join(t_cuoi, by = "ma_nc") %>%
  mutate(tA = as.numeric(as.Date(egfr_xac_nhan_A) - ngay_t0) / 365.25,
         tB = as.numeric(as.Date(egfr_xac_nhan_B) - ngay_t0) / 365.25,
         bcA = !is.na(tA), bcB = !is.na(tB),
         tgA = ifelse(bcA, tA, t_cuoi), tgB = ifelse(bcB, tB, t_cuoi),
         mot_lan_duoi = !is.na(egfr_bat_thuong_dau))

# ---- 2. Bảng 1 và biến cố -------------------------------------------------------
message("[2/10] Bảng đặc điểm nền và biến cố ...")
bang_1_cot <- function(d) {
  c(`Số bệnh nhân` = as.character(nrow(d)),
    `Tuổi tại t0 (năm)` = mo_ta_so(d$tuoi_t0),
    `Nữ, n (%)` = mo_ta_nhi(d$nu == 1),
    `eGFR tại t0 (mL/phút/1,73 m²)` = mo_ta_so(d$egfr_t0),
    `Có ACR trong ± 90 ngày quanh t0, n (%)` = mo_ta_nhi(!is.na(d$acr_t0)),
    `ACR tại t0 (mg/g), nếu có` = mo_ta_so(d$acr_t0),
    `HbA1c tại t0 (%)` = mo_ta_so(d$hba1c_t0),
    `… thiếu HbA1c, n` = as.character(sum(is.na(d$hba1c_t0))),
    `Có lượt khám (PDF) trong ± 1 năm quanh t0, n (%)` = mo_ta_nhi(d$luot_quanh_t0),
    `Có đơn thuốc trong ± 1 năm quanh t0, n (%)` = mo_ta_nhi(d$thuoc_quanh_t0),
    `Có đơn thuốc bất kỳ lúc nào, n (%)` = mo_ta_nhi(d$co_don_thuoc_bat_ky),
    `BMI (kg/m²), lượt gần t0 nhất trong ± 1 năm` = mo_ta_so(d$bmi),
    `… thiếu BMI, n` = as.character(sum(is.na(d$bmi))),
    `Huyết áp tâm thu (mmHg), lượt gần t0 nhất trong ± 1 năm` = mo_ta_so(d$ha_tam_thu, 0),
    `… thiếu huyết áp, n` = as.character(sum(is.na(d$ha_tam_thu))),
    `Tăng huyết áp (I10–I15) ghi nhận đến 1 năm sau t0, n (%)` = mo_ta_nhi(d$tang_huyet_ap),
    `Bệnh tim mạch (I20–I25, I50, I60–I69, I70), n (%)` = mo_ta_nhi(d$benh_tim_mach),
    `Thuốc kê trong ± 1 năm quanh t0: ức chế RAAS, n (%)` = mo_ta_nhi(d$uc_raas),
    `… SGLT2i, n (%)` = mo_ta_nhi(d$sglt2i),
    `… GLP-1 RA, n (%)` = mo_ta_nhi(d$glp1ra),
    `… Metformin, n (%)` = mo_ta_nhi(d$metformin),
    `… Insulin, n (%)` = mo_ta_nhi(d$insulin),
    `… Sulfonylurea, n (%)` = mo_ta_nhi(d$sulfonylurea),
    `… DPP-4i, n (%)` = mo_ta_nhi(d$dpp4i),
    `… Statin, n (%)` = mo_ta_nhi(d$statin),
    `Metformin kê bất kỳ lúc nào, n (%)` = mo_ta_nhi(d$metformin_bat_ky),
    `Thời gian theo dõi đến lần đo eGFR cuối (năm)` = mo_ta_so(d$t_cuoi, 2),
    `Số lần đo eGFR (ngoài bối cảnh cấp tính)` = mo_ta_so(d$so_do, 0),
    `Khoảng cách giữa hai lần đo (tháng)` = mo_ta_so(d$khoang_cach_thang))
}
d_doc <- filter(bn, ma_nc %in% ids_doc); d_mm <- filter(bn, ma_nc %in% ids_mm)
bang_1 <- tibble(dac_diem = names(bang_1_cot(d_doc)),
                 nhom_phan_tich_doc = bang_1_cot(d_doc),
                 nhom_moi_mac = bang_1_cot(d_mm),
                 moi_mac_co_bien_co_A = bang_1_cot(filter(d_mm, bcA)),
                 moi_mac_khong_bien_co_A = bang_1_cot(filter(d_mm, !bcA)))

nam_nguoi <- sum(d_mm$tgA[d_mm$tgA > 0], na.rm = TRUE)
bang_2 <- tibble(
  chi_tieu = c("Số người ở nguy cơ (nhóm mới mắc)", "Tổng số năm-người theo dõi",
               "Có ít nhất 1 lần eGFR < c (chưa xác nhận)", "Biến cố T_obs — quy tắc A (không xen lần bình thường)",
               "Biến cố T_obs — quy tắc B (cho phép xen lần bình thường)", "Tỷ suất quy tắc A (/100 năm-người)",
               "Tỷ suất quy tắc B (/100 năm-người)", "Tích lũy 1 năm, quy tắc A (KM, KTC 95%)",
               "Tích lũy 2 năm, quy tắc A (KM, KTC 95%)", "Tích lũy 1 năm, quy tắc B (KM, KTC 95%)",
               "Tích lũy 2 năm, quy tắc B (KM, KTC 95%)", "Tỷ lệ số biến cố B/A"),
  gia_tri = c(nrow(d_mm), f1(nam_nguoi), sum(d_mm$mot_lan_duoi), sum(d_mm$bcA), sum(d_mm$bcB),
              f1(ty_suat(d_mm$tgA, d_mm$bcA), 2), f1(ty_suat(d_mm$tgB, d_mm$bcB), 2),
              km(d_mm$tgA, d_mm$bcA)[1], km(d_mm$tgA, d_mm$bcA)[2], km(d_mm$tgB, d_mm$bcB)[1], km(d_mm$tgB, d_mm$bcB)[2],
              f1(sum(d_mm$bcB) / max(1, sum(d_mm$bcA)), 2)))
nhom_egfr <- function(x) cut(x, c(C0, C0 + 5, C0 + 15, C0 + 30, Inf), right = FALSE,
                             labels = paste0(c(C0, C0 + 5, C0 + 15, C0 + 30), c("–<", "–<", "–<", "+"), c(C0 + 5, C0 + 15, C0 + 30, "")))
bang_2b <- d_mm %>% mutate(nhom_egfr_t0 = nhom_egfr(egfr_t0)) %>%
  group_by(nhom_egfr_t0) %>%
  summarise(so_bn = n(), nam_nguoi = round(sum(pmax(tgA, 0), na.rm = TRUE), 1),
            co_it_nhat_1_lan_duoi_nguong = sum(mot_lan_duoi), bien_co_A = sum(bcA), bien_co_B = sum(bcB),
            ty_suat_A_100nn = round(100 * bien_co_A / pmax(nam_nguoi, 1e-9), 2), .groups = "drop")

# ---- 3. mô hình hỗn hợp tuyến tính --------------------------------------------
message("[3/10] Mô hình hỗn hợp tuyến tính cho quỹ đạo eGFR ...")
dm <- filter(dl, ma_nc %in% ids_mm)
dd <- filter(dl, ma_nc %in% ids_doc)
dk <- nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200, niterEM = 50, returnObject = TRUE)
khop_lmm <- function(d, ct, ml = FALSE, chuoi = FALSE) {
  m <- if (ml) "ML" else "REML"
  thu <- function(rnd, cor) tryCatch(suppressWarnings(
    nlme::lme(fixed = ct, random = rnd, correlation = cor, data = d, method = m, control = dk, na.action = na.omit)),
    error = function(e) NULL)
  if (chuoi) {   # M2s: tương quan chuỗi hàm mũ (+ nugget = phần sai số đo thuần túy)
    f <- thu(~ t | ma_nc, nlme::corExp(form = ~ t | ma_nc, nugget = TRUE))
    if (is.null(f)) f <- thu(~ t | ma_nc, nlme::corExp(form = ~ t | ma_nc))
    return(f)
  }
  f <- thu(~ t | ma_nc, NULL)
  if (is.null(f)) f <- thu(~ 1 | ma_nc, NULL)
  f
}
CT1 <- egfr ~ t
CT2 <- egfr ~ t * (tuoi_c + nu)
RHS2 <- ~ t * (tuoi_c + nu)
# Mô hình dự báo chính (phiên bản 2): khớp trên nhóm phân tích dọc, không chọn theo eGFR đo tại t0.
# m2, m2s: trên nhóm phân tích dọc; m2_mm, m2s_mm: trên nhóm mới mắc (cách làm cũ, để so sánh).
m1_doc <- khop_lmm(dd, CT1); m1 <- khop_lmm(dm, CT1)
m2 <- khop_lmm(dd, CT2); m2_mm <- khop_lmm(dm, CT2)
if (is.null(m2)) stop("Không khớp được mô hình hỗn hợp trên nhóm phân tích dọc.")
m2s <- khop_lmm(dd, CT2, chuoi = TRUE); m2s_mm <- khop_lmm(dm, CT2, chuoi = TRUE)
# kiểm định độ cong trên nhóm phân tích dọc:
#  (a) phần cố định: t tuyến tính so với t + t² và so với spline tự nhiên 3 bậc tự do (ML, vì khác hệ số cố định);
#  (b) từng người: thêm hệ số t² ngẫu nhiên (cùng phần cố định t + t², REML; giả thuyết trên biên -> p bảo thủ)
m1_ml <- khop_lmm(dd, CT1, TRUE); m1q_ml <- khop_lmm(dd, egfr ~ t + I(t^2), TRUE)
p_cong <- tryCatch(anova(m1_ml, m1q_ml)$`p-value`[2], error = function(e) NA)
m1sp_ml <- tryCatch(suppressWarnings(nlme::lme(egfr ~ splines::ns(t, df = 3), random = ~ t | ma_nc, data = dd,
                                                method = "ML", control = dk)), error = function(e) NULL)
p_spline <- tryCatch(anova(m1_ml, m1sp_ml)$`p-value`[2], error = function(e) NA)
m1qq_reml <- tryCatch(suppressWarnings(nlme::lme(egfr ~ t + I(t^2), random = list(ma_nc = nlme::pdDiag(~ t + I(t^2))),
                                                  data = dd, control = dk)), error = function(e) NULL)
m1q_reml_diag <- tryCatch(suppressWarnings(nlme::lme(egfr ~ t + I(t^2), random = list(ma_nc = nlme::pdDiag(~ t)),
                                                      data = dd, control = dk)), error = function(e) NULL)
p_t2_ngau_nhien <- tryCatch(anova(m1q_reml_diag, m1qq_reml)$`p-value`[2], error = function(e) NA)
sd_t2_ngau_nhien <- tryCatch(sqrt(as.matrix(nlme::getVarCov(m1qq_reml))[3, 3]), error = function(e) NA)
# kiểm định tương quan chuỗi: M2 lồng trong M2s (cùng hệ số cố định, REML). Dưới H0 (không có tương quan chuỗi)
# tham số tầm tương quan psi không định danh được (bài toán Davies), nên giá trị p chỉ để tham khảo.
p_chuoi <- tryCatch(anova(m2, m2s)$`p-value`[2], error = function(e) NA)
# M3: thêm HbA1c nền (người có HbA1c), trên nhóm phân tích dọc
dm3 <- dd %>% left_join(select(bn, ma_nc, hba1c_t0), by = "ma_nc") %>% mutate(hba1c_c = hba1c_t0 - 7) %>% filter(!is.na(hba1c_c))
m3 <- if (n_distinct(dm3$ma_nc) >= 30) khop_lmm(dm3, egfr ~ t * (tuoi_c + nu + hba1c_c)) else NULL

bang_he_so <- function(f, ten) {
  if (is.null(f)) return(NULL)
  tt <- summary(f)$tTable
  tibble(mo_hinh = ten, he_so = rownames(tt), uoc_luong = tt[, "Value"], sai_so_chuan = tt[, "Std.Error"],
         ktc_duoi = tt[, "Value"] - 1.96 * tt[, "Std.Error"], ktc_tren = tt[, "Value"] + 1.96 * tt[, "Std.Error"],
         p = tt[, "p-value"], so_bn = f$dims$ngrps[[1]], so_lan_do = f$dims$N)
}
bang_3 <- bind_rows(bang_he_so(m1_doc, "M1 — nhóm phân tích dọc: eGFR ~ t"),
                    bang_he_so(m1, "M1 — nhóm mới mắc: eGFR ~ t"),
                    bang_he_so(m2, "M2 — nhóm phân tích dọc: eGFR ~ t × (tuổi + nữ)"),
                    bang_he_so(m2s, "M2s — như M2 + tương quan chuỗi (nhóm dọc)"),
                    bang_he_so(m3, "M3 — nhóm dọc có HbA1c: eGFR ~ t × (tuổi + nữ + HbA1c)"),
                    bang_he_so(m2_mm, "M2_mm — cách cũ, khớp trên nhóm mới mắc")) %>%
  mutate(across(c(uoc_luong, sai_so_chuan, ktc_duoi, ktc_tren), ~ round(.x, 3)), p = signif(p, 3))
tham_so_tq <- function(f) {
  cs_ <- f$modelStruct$corStruct
  if (is.null(cs_)) return(c(range = NA_real_, nugget = NA_real_))
  v <- coef(cs_, unconstrained = FALSE)
  c(range = unname(v["range"]), nugget = if ("nugget" %in% names(v)) unname(v["nugget"]) else 0)
}
tham_so_nn <- function(f, ten) {
  if (is.null(f)) return(NULL)
  D <- as.matrix(nlme::getVarCov(f)); tq <- tham_so_tq(f)
  tibble(mo_hinh = ten, sd_he_so_chan = sqrt(D[1, 1]),
         sd_do_doc = if (ncol(D) > 1) sqrt(D[2, 2]) else NA_real_,
         tuong_quan_chan_doc = if (ncol(D) > 1) D[1, 2] / sqrt(D[1, 1] * D[2, 2]) else NA_real_,
         sigma_eps = f$sigma,
         psi_tam_tuong_quan_nam = tq["range"], nu_nugget = tq["nugget"],
         tuong_quan_2_lan_cach_3_thang = if (is.na(tq["range"])) 0 else (1 - tq["nugget"]) * exp(-0.25 / tq["range"]),
         AIC = AIC(f), BIC = BIC(f),
         he_so_ngau_nhien = if (ncol(D) > 1) "chặn + độ dốc" else "chỉ chặn (độ dốc không hội tụ)")
}
bang_4 <- bind_rows(tham_so_nn(m1_doc, "M1 — nhóm dọc"), tham_so_nn(m1, "M1 — mới mắc"),
                    tham_so_nn(m2, "M2 — nhóm dọc"), tham_so_nn(m2s, "M2s — nhóm dọc, tương quan chuỗi"),
                    tham_so_nn(m3, "M3 — nhóm dọc, có HbA1c"), tham_so_nn(m2_mm, "M2_mm — mới mắc (cách cũ)")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)),
         p_kiem_dinh = case_when(mo_hinh == "M1 — nhóm dọc" ~ paste0("t² cố định: p = ", signif(p_cong, 3),
                                                                     "; spline 3 bậc tự do: p = ", signif(p_spline, 3),
                                                                     "; t² ngẫu nhiên: p = ", signif(p_t2_ngau_nhien, 3)),
                                 mo_hinh == "M2s — nhóm dọc, tương quan chuỗi" ~ paste0("M2s vs M2: p = ", signif(p_chuoi, 3), " (tham khảo)"),
                                 TRUE ~ ""))

# ---- 4. dự báo động, kiểm định chéo theo bệnh nhân ----------------------------
message("[4/10] Dự báo động (kiểm định chéo ", PT$so_phan_cv, " phần) — có thể mất vài phút ...")
tham_so_mh <- function(f) list(b = nlme::fixef(f), D = as.matrix(nlme::getVarCov(f)), s2 = f$sigma^2,
                               Vbeta = as.matrix(vcov(f)), tq = tham_so_tq(f))
ma_tran_R <- function(t1, t2, tq) {           # ma trận tương quan R của sai số trong cùng người
  d <- abs(outer(t1, t2, "-"))
  if (is.na(tq["range"])) return((d < 1e-9) * 1)
  R <- (1 - tq["nugget"]) * exp(-d / tq["range"]); R[d < 1e-9] <- 1; R
}
thiet_ke <- function(tt, x0) {
  nd <- data.frame(t = tt, tuoi_c = x0$tuoi_c, nu = x0$nu, egfr = 0)
  list(X = model.matrix(RHS2, nd), Z = cbind(1, tt))
}
hau_nghiem <- function(mt, x0, t_p, y_p) {   # Bổ đề "phân phối hậu nghiệm": b_i | Y_i(s) ~ N(b̂_i, V_i)
  tk <- thiet_ke(t_p, x0); q <- ncol(mt$D)
  stopifnot(identical(colnames(tk$X), names(mt$b)))
  Zp <- tk$Z[, seq_len(q), drop = FALSE]
  Spp <- Zp %*% mt$D %*% t(Zp) + mt$s2 * ma_tran_R(t_p, t_p, mt$tq)
  Si <- solve(Spp); r <- y_p - drop(tk$X %*% mt$b)
  list(mt = mt, x0 = x0, q = q, t_p = t_p, Zp = Zp, Si = Si, r = r,
       bh = drop(mt$D %*% t(Zp) %*% Si %*% r), Vb = mt$D - mt$D %*% t(Zp) %*% Si %*% Zp %*% mt$D)
}
m_that <- function(ps, tt) {                  # eGFR thật m_i(u): trung bình m̂_i(u), hiệp phương sai (+ sai số của β̂)
  tk <- thiet_ke(tt, ps$x0); Z <- tk$Z[, seq_len(ps$q), drop = FALSE]
  list(mu = drop(tk$X %*% ps$mt$b + Z %*% ps$bh), S = Z %*% ps$Vb %*% t(Z) + tk$X %*% ps$mt$Vbeta %*% t(tk$X))
}
y_tuong_lai <- function(ps, t_f) {            # giá trị ĐO tương lai Y_f | Y_i(s) (có sai số đo, có tương quan chuỗi)
  tk <- thiet_ke(t_f, ps$x0); Zf <- tk$Z[, seq_len(ps$q), drop = FALSE]; mt <- ps$mt
  Sfp <- Zf %*% mt$D %*% t(ps$Zp) + mt$s2 * ma_tran_R(t_f, ps$t_p, mt$tq)
  Sff <- Zf %*% mt$D %*% t(Zf) + mt$s2 * ma_tran_R(t_f, t_f, mt$tq)
  list(mu = drop(tk$X %*% mt$b + Sfp %*% ps$Si %*% ps$r),
       S = Sff - Sfp %*% ps$Si %*% t(Sfp) + tk$X %*% mt$Vbeta %*% t(tk$X))
}
# P(X1 ≥ c, X2 ≥ c) với (X1, X2) ~ N2(mu, S); thuật toán Genz (TVPACK, sai số tuyệt đối ~1e-6)
p2_tren <- function(mu, S) {
  S <- (S + t(S)) / 2 + diag(1e-10, 2)
  p <- tryCatch(mvtnorm::pmvnorm(upper = c(-C0, -C0), mean = -mu, sigma = S,
                                 algorithm = mvtnorm::TVPACK(abseps = 1e-6))[1],
                error = function(e) mvtnorm::pmvnorm(lower = c(C0, C0), upper = c(Inf, Inf), mean = mu, sigma = S,
                                                     algorithm = mvtnorm::GenzBretz(abseps = 1e-6))[1])
  min(max(p, 0), 1)
}
# P(X1 ≥ c, X2 < c) với (X1, X2) ~ N2(mu, S): đổi dấu X1 để dùng TVPACK (chỉ nhận cận trên)
p2_tren_duoi <- function(mu, S) {
  S <- (S + t(S)) / 2 + diag(1e-10, 2); S2 <- S; S2[1, 2] <- S2[2, 1] <- -S[1, 2]
  p <- tryCatch(mvtnorm::pmvnorm(upper = c(-C0, C0), mean = c(-mu[1], mu[2]), sigma = S2,
                                 algorithm = mvtnorm::TVPACK(abseps = 1e-6))[1],
                error = function(e) mvtnorm::pmvnorm(lower = c(C0, -Inf), upper = c(Inf, C0), mean = mu, sigma = S,
                                                     algorithm = mvtnorm::GenzBretz(abseps = 1e-6))[1])
  min(max(p, 0), 1)
}
# π_i(s, w) = P(T* ≤ s+w | T* > s, Y_i(s)) = Φ2(z(s), −z(s+w); −r(s,s+w)) / Φ2(z(0), z(s); r(0,s))   [Định lý 2.2]
# (tử số = P(m(s) ≥ c, m(s+w) < c): với quỹ đạo affine, m(s) ≥ c và m(s+w) < c kéo theo m(0) ≥ c).
# Tại s = 0 mẫu số = Φ(z(0)). Nếu mẫu số < 1e-12 (dữ liệu cho thấy gần như chắc chắn đã mắc thật trước s),
# gán π = 1 và đánh dấu (pi_cat = TRUE).
pi_tsao <- function(ps, s) {
  if (s <= 1e-9) {
    m <- m_that(ps, c(0, w))
    tu <- p2_tren_duoi(m$mu, m$S); mau <- pnorm((m$mu[1] - C0) / sqrt(m$S[1, 1]))
  } else {
    m <- m_that(ps, c(0, s, s + w))
    tu <- p2_tren_duoi(m$mu[c(2, 3)], m$S[c(2, 3), c(2, 3)]); mau <- p2_tren(m$mu[c(1, 2)], m$S[c(1, 2), c(1, 2)])
  }
  if (mau < 1e-12) return(c(pi = 1, cat = 1))
  c(pi = min(max(tu / mau, 0), 1), cat = 0)
}
# phiên bản không điều kiện (cũ): P(min_{u∈[s, s+w]} m(u) < c) — chỉ để so sánh (Nhận xét "phiên bản không điều kiện")
pi_khong_dk <- function(ps, s) { m <- m_that(ps, c(s, s + w)); 1 - p2_tren(m$mu, m$S) }
# π_i^obs(s, w): Thuật toán "ước lượng π^obs" — Monte Carlo trên phân phối của giá trị đo tương lai
pi_obs <- function(ps, y_p, t_f, s, xen = FALSE, R = PT$so_mo_phong) {
  if (!length(t_f)) return(0)    # không có lần đo nào trong cửa sổ → không thể quan sát được biến cố
  yf <- y_tuong_lai(ps, t_f)
  L <- chol(yf$S + diag(1e-8, length(t_f)))
  Y <- matrix(rnorm(R * length(t_f)), R) %*% L + matrix(yf$mu, R, length(t_f), byrow = TRUE)
  tt <- round(c(ps$t_p, t_f) * 365.25); bt_cu <- y_p < C0; lo <- s * 365.25 + 0.5; hi <- (s + w) * 365.25 + 0.5
  mean(apply(Y, 1, function(y) { tx <- xac_nhan(tt, c(bt_cu, y < C0), cho_phep_xen = xen); !is.na(tx) && tx > lo && tx <= hi }))
}

ids <- unique(dm$ma_nc)                    # người cần dự báo: nhóm mới mắc
phan <- setNames(sample(rep(seq_len(PT$so_phan_cv), length.out = length(ids))), ids)
co_chuoi <- !is.null(m2s)
kq_bn <- list(); kq_do <- list(); hoi_tu <- list()
ghi_hoi_tu <- function(f, mh, k) {
  hoi_tu[[length(hoi_tu) + 1]] <<- tibble(phan = k, mo_hinh = mh,
    trang_thai = if (is.null(f)) "không khớp được" else if (ncol(as.matrix(nlme::getVarCov(f))) == 1) "chỉ hệ số chặn ngẫu nhiên" else "đủ (chặn + độ dốc)")
}
for (k in seq_len(PT$so_phan_cv)) {
  ra_k <- ids[phan == k]
  hl_doc <- filter(dd, !ma_nc %in% ra_k)     # huấn luyện: nhóm phân tích dọc, bỏ người của phần k
  hl_mm  <- filter(dm, !ma_nc %in% ra_k)     # cách cũ: chỉ nhóm mới mắc
  f_ds <- list(M2 = khop_lmm(hl_doc, CT2), M2s = if (co_chuoi) khop_lmm(hl_doc, CT2, chuoi = TRUE) else NULL,
               M2_mm = khop_lmm(hl_mm, CT2))
  for (mh in names(f_ds)) if (mh != "M2s" || co_chuoi) ghi_hoi_tu(f_ds[[mh]], mh, k)
  ds_mh <- lapply(Filter(Negate(is.null), f_ds), tham_so_mh)
  if (!"M2" %in% names(ds_mh)) next
  for (id in ra_k) {
    di <- filter(dm, ma_nc == id); x0 <- di[1, c("tuoi_c", "nu")]; bi <- bn[bn$ma_nc == id, ]
    for (s in PT$moc_s) {
      if (!is.na(bi$tA) && bi$tA <= s + 1e-9) next          # đã có biến cố quan sát (quy tắc A) trước mốc s
      if (bi$t_cuoi <= s + 1e-9) next                         # không còn theo dõi sau s
      cu <- filter(di, t <= s + 1e-9); moi <- filter(di, t > s + 1e-9, t <= s + w + 1e-9)
      if (!nrow(cu)) next                                    # không có lần đo nào đến s (không xảy ra khi t0 là lần đo đầu)
      biet <- (!is.na(bi$tA) && bi$tA <= s + w) || bi$t_cuoi >= s + w - 1e-9
      nguy_co_B <- is.na(bi$tB) || bi$tB > s + 1e-9
      biet_B <- (!is.na(bi$tB) && bi$tB <= s + w) || bi$t_cuoi >= s + w - 1e-9
      for (mh in names(ds_mh)) {
        ps <- hau_nghiem(ds_mh[[mh]], x0, cu$t, cu$egfr)
        pp <- pi_tsao(ps, s)
        chinh <- mh == "M2"                                    # π^obs (Monte Carlo) chỉ tính cho mô hình chính
        kq_bn[[length(kq_bn) + 1]] <- tibble(
          ma_nc = id, s = s, mo_hinh = mh, so_lan_do_den_s = nrow(cu), so_lan_do_trong_cua_so = nrow(moi),
          egfr_gan_nhat = tail(cu$egfr, 1), egfr_t0 = bi$egfr_t0,
          tA = coalesce(bi$tA, Inf), tB = coalesce(bi$tB, Inf), t_cuoi = bi$t_cuoi,
          pi = pp[["pi"]], pi_cat = pp[["cat"]] == 1, pi_khong_dk = pi_khong_dk(ps, s),
          pi_obs_A = if (chinh) pi_obs(ps, cu$egfr, moi$t, s) else NA_real_,
          pi_obs_B = if (chinh) pi_obs(ps, cu$egfr, moi$t, s, xen = TRUE) else NA_real_,
          biet_tinh_trang = biet, nguy_co_B = nguy_co_B, biet_B = biet_B,
          bien_co_A = !is.na(bi$tA) && bi$tA > s && bi$tA <= s + w + 1e-9,
          bien_co_B = !is.na(bi$tB) && bi$tB > s && bi$tB <= s + w + 1e-9)
        if (nrow(moi)) {
          yf <- y_tuong_lai(ps, moi$t)
          kq_do[[length(kq_do) + 1]] <- tibble(ma_nc = id, s = s, mo_hinh = mh, t = moi$t, egfr = moi$egfr,
                                               du_doan = yf$mu, sd_du_doan = sqrt(diag(yf$S)), gan_nhat = tail(cu$egfr, 1))
        }
      }
    }
  }
  message("      phần ", k, "/", PT$so_phan_cv, " xong")
}
hoi_tu <- bind_rows(hoi_tu) %>% count(mo_hinh, trang_thai, name = "so_phan")
kq_bn <- bind_rows(kq_bn); kq_do <- bind_rows(kq_do)

# ---- đánh giá dự báo giá trị eGFR: RMSE, MAE, độ phủ; khoảng tin cậy bootstrap (theo bệnh nhân) cho chênh lệch
bang_5 <- kq_do %>% group_by(s, mo_hinh) %>% group_modify(function(d, g) {
  rm_ <- function(x) sqrt(mean(x^2))
  ds <- split(seq_len(nrow(d)), d$ma_nc)
  chenh <- function(idx) c(rm_(d$egfr[idx] - d$du_doan[idx]) - rm_(d$egfr[idx] - d$gan_nhat[idx]),
                           mean(abs(d$egfr[idx] - d$du_doan[idx])) - mean(abs(d$egfr[idx] - d$gan_nhat[idx])))
  bs <- replicate(PT$so_bootstrap, chenh(unlist(ds[sample(length(ds), replace = TRUE)], use.names = FALSE)))
  tibble(so_bn = n_distinct(d$ma_nc), so_lan_do = nrow(d),
         RMSE_mo_hinh = rm_(d$egfr - d$du_doan), RMSE_gia_tri_gan_nhat = rm_(d$egfr - d$gan_nhat),
         chenh_RMSE = chenh(seq_len(nrow(d)))[1],
         chenh_RMSE_ktc = paste0(f1(quantile(bs[1, ], .025), 2), "; ", f1(quantile(bs[1, ], .975), 2)),
         MAE_mo_hinh = mean(abs(d$egfr - d$du_doan)), MAE_gia_tri_gan_nhat = mean(abs(d$egfr - d$gan_nhat)),
         chenh_MAE = chenh(seq_len(nrow(d)))[2],
         chenh_MAE_ktc = paste0(f1(quantile(bs[2, ], .025), 2), "; ", f1(quantile(bs[2, ], .975), 2)),
         do_phu_KDB95 = mean(abs(d$egfr - d$du_doan) <= 1.96 * d$sd_du_doan))
}) %>% ungroup() %>% mutate(across(where(is.double), ~ round(.x, 3)))

# ---- đánh giá dự báo biến cố tại từng mốc (không gộp các mốc) --------------------------------------
# Tập nguy cơ tại s: chưa có biến cố quan sát đến s và còn theo dõi sau s (đã lọc trong vòng lặp).
# T = thời điểm xác nhận (Inf nếu không), C = lần đo eGFR cuối.
#  - nguy cơ quan sát: 1 − S_KM(s+w | s), Kaplan–Meier với kiểm duyệt tại lần đo cuối, KTC Greenwood (thang log)
#  - IPCW (Gerds & Schumacher 2006): người có biến cố trong cửa sổ có trọng số 1/G(T−), người không có biến cố
#    và được theo dõi qua s+w có trọng số 1/G(w), người bị kiểm duyệt trong cửa sổ có trọng số 0
#  - Brier theo IPCW; IPA = 1 − Brier / Brier của mô hình không biến dự báo (nguy cơ KM chung)
#  - AUC phụ thuộc thời gian, tích lũy/động, theo IPCW (Blanche và cs. 2013)
p_poisson <- function(o, e) if (is.na(e) || e <= 0) NA_real_ else poisson.test(round(o), T = e)$p.value
chuan_bi_moc <- function(TT, C, s) {
  tg <- pmin(TT, C) - s; ev <- as.integer(TT <= C)
  y <- as.integer(TT <= s + w + 1e-9 & ev == 1); biet <- y == 1 | C >= s + w - 1e-9
  km <- survival::survfit(survival::Surv(tg, ev) ~ 1)
  sm <- summary(km, times = w, extend = TRUE)
  kc <- survival::survfit(survival::Surv(tg, 1 - ev) ~ 1)
  G <- stepfun(kc$time, c(1, kc$surv))
  wt <- ifelse(y == 1, 1 / pmax(G(tg - 1e-9), 1e-6), ifelse(biet, 1 / max(G(w - 1e-9), 1e-6), 0))
  se_log <- if (1 - sm$surv > 0) sm$std.err / (1 - sm$surv) else NA_real_   # se của log(1 − S)
  list(y = y, biet = biet, nguy_co_km = 1 - sm$surv, se_log = se_log, wt = wt, n = length(TT))
}
auc_ipcw <- function(p, cb) {
  ca <- cb$y == 1; dc <- cb$y == 0 & cb$biet
  if (!any(ca) || !any(dc)) return(NA_real_)
  pd <- p[dc]; f <- vapply(p[ca], function(x) mean((pd < x) + 0.5 * (pd == x)), 0)
  sum(cb$wt[ca] * f) / sum(cb$wt[ca])
}
chi_so <- function(p, cb) {
  br <- sum(cb$wt * (cb$y - p)^2) / cb$n; br0 <- sum(cb$wt * (cb$y - cb$nguy_co_km)^2) / cb$n
  c(auc = auc_ipcw(p, cb), brier = br, brier0 = br0, ipa = if (br0 > 0) 1 - br / br0 else NA_real_)
}
ktc_bs <- function(d, f_cb, f_val, B = PT$so_bootstrap) {   # KTC 95% bootstrap theo bệnh nhân
  v <- replicate(B, { i <- sample(nrow(d), replace = TRUE); tryCatch(f_val(d[i, ], f_cb(d[i, ])), error = function(e) NA_real_) })
  if (is.null(dim(v))) v <- matrix(v, nrow = 1)
  apply(v, 1, function(x) paste0(f1(quantile(x, .025, na.rm = TRUE), 3), "–", f1(quantile(x, .975, na.rm = TRUE), 3)))
}
danh_gia_moc <- function(d, qt = "A", s_moc) {
  TT <- d[[paste0("t", qt)]]; cb <- chuan_bi_moc(TT, d$t_cuoi, s_moc)
  E <- sum(d$pi); Ekm <- cb$n * cb$nguy_co_km; oe <- cb$nguy_co_km / mean(d$pi)
  cs <- chi_so(d$pi, cb); cs_l <- chi_so(-d$egfr_gan_nhat, cb)
  f_cb <- function(x) chuan_bi_moc(x[[paste0("t", qt)]], x$t_cuoi, s_moc)
  bs <- ktc_bs(d, f_cb, function(x, c) c(chi_so(x$pi, c)[c("auc", "brier", "ipa")], auc_last = chi_so(-x$egfr_gan_nhat, c)[["auc"]]))
  yb <- cb$y[cb$biet]
  tibble(so_nguoi_nguy_co = cb$n, so_bien_co_quan_sat = sum(cb$y), so_nguoi_biet_tinh_trang = sum(cb$biet),
         nguy_co_KM = cb$nguy_co_km,
         nguy_co_KM_ktc = paste0(f1(100 * cb$nguy_co_km * exp(-1.96 * cb$se_log), 1), "–", f1(100 * cb$nguy_co_km * exp(1.96 * cb$se_log), 1), "%"),
         so_bien_co_KM = Ekm, ky_vong_pi = E, trung_binh_pi = mean(d$pi),
         OE_KM = oe, OE_KM_ktc_chi_KM = paste0(f1(oe * exp(-1.96 * cb$se_log), 2), "–", f1(oe * exp(1.96 * cb$se_log), 2)),
         p_OE_KM = if (is.na(cb$se_log)) NA_real_ else 2 * pnorm(-abs(log(oe) / cb$se_log)),
         AUC_pi = cs[["auc"]], AUC_pi_ktc = bs[1], Brier_pi = cs[["brier"]], Brier_pi_ktc = bs[2],
         Brier_khong_bien = cs[["brier0"]], IPA_pi = cs[["ipa"]], IPA_pi_ktc = bs[3],
         AUC_egfr_gan_nhat = cs_l[["auc"]], AUC_egfr_gan_nhat_ktc = bs[4],
         OE_cu_bi_chech = sum(yb) / sum(d$pi[cb$biet]), p_OE_cu = p_poisson(sum(yb), sum(d$pi[cb$biet])),
         so_pi_bi_cat = sum(d$pi_cat))
}
# π^obs dự báo biến cố QUAN SÁT với lịch đo thực tế (đã chứa kiểm duyệt): so trực tiếp với số biến cố quan sát
# trên toàn tập nguy cơ, không cần trọng số. Người không có lần đo nào trong cửa sổ có π^obs = 0 và chắc chắn
# không có biến cố quan sát: báo cáo số người này và AUC khi bỏ họ ra.
danh_gia_pobs <- function(d, qt = "A") {
  y <- d[[paste0("bien_co_", qt)]]; po <- d[[paste0("pi_obs_", qt)]]; co_do <- d$so_lan_do_trong_cua_so > 0
  a1 <- auc_ci(po, y); a2 <- auc_ci(po[co_do], y[co_do])
  tibble(so_nguoi_nguy_co = nrow(d), khong_co_lan_do_trong_cua_so = sum(!co_do),
         quan_sat = sum(y), ky_vong_pi_obs = sum(po), OE_pi_obs = sum(y) / sum(po), p_OE_pi_obs = p_poisson(sum(y), sum(po)),
         AUC_pi_obs = a1[1], AUC_pi_obs_ktc = paste0(f1(a1[2], 3), "–", f1(a1[3], 3)),
         AUC_pi_obs_chi_nguoi_co_do = a2[1], AUC_pi_obs_chi_nguoi_co_do_ktc = paste0(f1(a2[2], 3), "–", f1(a2[3], 3)),
         Brier_pi_obs = mean((po - y)^2))
}
lam_tron <- function(df) mutate(df, across(where(is.double), ~ signif(.x, 3)))
bang_6 <- kq_bn %>% group_by(mo_hinh, s) %>% group_modify(~ danh_gia_moc(.x, "A", .y$s)) %>% ungroup() %>% lam_tron()
bang_6p <- kq_bn %>% filter(mo_hinh == "M2") %>% group_by(s) %>% group_modify(~ danh_gia_pobs(.x, "A")) %>% ungroup() %>% lam_tron()

# ---- 5. Cox khám phá + Schoenfeld -------------------------------------------------
message("[5/10] Cox khám phá và kiểm định Schoenfeld ...")
f_cox <- tryCatch(survival::coxph(survival::Surv(tgA, bcA) ~ I(egfr_t0 / 10), data = filter(d_mm, tgA > 0)),
                  error = function(e) NULL)
zph <- if (!is.null(f_cox)) tryCatch(survival::cox.zph(f_cox, transform = "km"), error = function(e) NULL) else NULL
bang_7 <- if (is.null(f_cox)) tibble(bien = "eGFR tại t0", loi = "không khớp được mô hình Cox") else {
  sm <- summary(f_cox)
  tibble(bien = "eGFR tại t0 (mỗi 10 mL/phút/1,73 m²)", HR = sm$conf.int[1, 1], ktc_duoi = sm$conf.int[1, 3],
         ktc_tren = sm$conf.int[1, 4], p = sm$coefficients[1, 5], C_index = sm$concordance[1], so_bien_co = f_cox$nevent,
         Schoenfeld_chisq = if (!is.null(zph)) zph$table[1, "chisq"] else NA_real_,
         Schoenfeld_p = if (!is.null(zph)) zph$table[1, "p"] else NA_real_) %>% lam_tron()
}

# ---- 6. kiểm tra giả thiết ----------------------------------------------------------
message("[6/10] Kiểm tra giả thiết (Q–Q, lịch khám) ...")
phan_du <- residuals(m2, type = "normalized")
re2 <- nlme::ranef(m2)
sw <- function(x) { x <- x[!is.na(x)]; if (length(x) < 3 || length(x) > 5000) NA_real_ else shapiro.test(x)$p.value }
# lịch khám có phụ thuộc eGFR vừa đo? (kiểm tra gián tiếp (G2) và (G2′), mục "Tóm tắt giả thiết")
lich <- dm %>% arrange(ma_nc, t) %>% group_by(ma_nc) %>%
  mutate(khoang_ngay = (lead(t) - t) * 365.25, egfr_truoc = egfr) %>% ungroup() %>%
  filter(!is.na(khoang_ngay), khoang_ngay > 0) %>% mutate(duoi_c = egfr_truoc < C0, egfr_10 = (egfr_truoc - C0) / 10)
f_lich <- tryCatch(nlme::lme(log(khoang_ngay) ~ egfr_10, random = ~ 1 | ma_nc, data = lich, control = dk),
                   error = function(e) NULL)
he_so_lich <- if (is.null(f_lich)) c(NA, NA, NA, NA) else {
  tt <- summary(f_lich)$tTable["egfr_10", ]; c(exp(tt["Value"]), exp(tt["Value"] - 1.96 * tt["Std.Error"]),
                                               exp(tt["Value"] + 1.96 * tt["Std.Error"]), tt["p-value"]) }
bang_8 <- tibble(
  kiem_tra = c("(G3) Độ cong: M1 so với M1 + t² (ML), p",
               "Cấu trúc sai số: M2 so với M2s (REML, p bảo thủ), p",
               "(G1) Shapiro–Wilk phần dư chuẩn hóa của M2, p",
               "(G1) Shapiro–Wilk BLUP hệ số chặn b0 của M2, p (chỉ phát hiện lệch lớn)",
               "(G1) Shapiro–Wilk BLUP độ dốc b1 của M2, p (chỉ phát hiện lệch lớn)",
               "Lịch khám: tỉ số khoảng cách đến lần đo kế tiếp, mỗi 10 đơn vị eGFR vừa đo cao hơn",
               "… KTC 95%", "… p",
               "Khoảng cách trung vị đến lần đo kế tiếp sau một lần eGFR < c (ngày)",
               "Khoảng cách trung vị đến lần đo kế tiếp sau một lần eGFR ≥ c (ngày)",
               "Khoảng cách giữa hai lần đo, người có biến cố A (tháng, trung vị)",
               "Khoảng cách giữa hai lần đo, người không có biến cố A (tháng, trung vị)"),
  gia_tri = c(signif(p_cong, 3), signif(p_chuoi, 3), signif(sw(phan_du), 3),
              signif(sw(re2[, 1]), 3), if (ncol(re2) > 1) signif(sw(re2[, 2]), 3) else NA,
              round(he_so_lich[1], 3), paste0(f1(he_so_lich[2], 3), "–", f1(he_so_lich[3], 3)), signif(he_so_lich[4], 3),
              round(median(lich$khoang_ngay[lich$duoi_c]), 0), round(median(lich$khoang_ngay[!lich$duoi_c]), 0),
              round(median(d_mm$khoang_cach_thang[d_mm$bcA], na.rm = TRUE), 1),
              round(median(d_mm$khoang_cach_thang[!d_mm$bcA], na.rm = TRUE), 1)))
bang_8$gia_tri <- as.character(bang_8$gia_tri)
bang_8$ghi_chu <- c("", "", "", "", "", "> 1: eGFR vừa đo càng thấp thì lần đo kế tiếp càng sớm (nếu có ý nghĩa thống kê: (G2) sai, (G2′) vẫn có thể đúng)",
                    "", "", paste0("số lần: ", sum(lich$duoi_c)), paste0("số lần: ", sum(!lich$duoi_c)), "", "")

# ---- 7. phân tích độ nhạy -----------------------------------------------------------
bang_10 <- list()
if (isTRUE(PT$chay_do_nhay)) {
  message("[7/10] Phân tích độ nhạy ...")
  tom_bc <- function(b, ten) tibble(phan_tich = ten, so_bn = nrow(b), so_lan_do = sum(b$so_do),
    bien_co_A = sum(b$bcA), bien_co_B = sum(b$bcB),
    ty_suat_A_100nn = round(ty_suat(b$tgA, b$bcA), 2), ty_suat_B_100nn = round(ty_suat(b$tgB, b$bcB), 2),
    tich_luy_2nam_A = km(b$tgA, b$bcA)[2], tich_luy_2nam_B = km(b$tgB, b$bcB)[2])

  # (1) quy tắc B làm định nghĩa biến cố chính: tập nguy cơ theo B, kết cục theo B
  bang_10$a_quy_tac_B <- kq_bn %>% filter(mo_hinh == "M2", nguy_co_B) %>% group_by(s) %>%
    group_modify(~ bind_cols(danh_gia_moc(.x, "B", .y$s), select(danh_gia_pobs(.x, "B"), quan_sat_pobs = quan_sat,
                                                          ky_vong_pi_obs, OE_pi_obs, p_OE_pi_obs, AUC_pi_obs))) %>%
    ungroup() %>% lam_tron()

  # (2) định nghĩa KDIGO đầy đủ (eGFR thấp HOẶC ACR cao kéo dài), trên nhóm có ACR nền trong ± cửa sổ và ACR nền < ngưỡng
  if (all(c("ckd_xac_nhan_A", "ckd_xac_nhan_B") %in% names(bn))) {
    acr_day <- cs %>% filter(!is.na(acr), !is.na(t_nam)) %>% transmute(ma_nc, t = t_nam, acr)
    t_cuoi_k <- cs %>% filter(la_dung(dung_cho_bien_co), !is.na(t_nam), t_nam >= 0, !is.na(egfr) | !is.na(acr)) %>%
      group_by(ma_nc) %>% summarise(t_cuoi_k = max(t_nam), .groups = "drop")
    bang_10$b_kdigo <- map_dfr(PT$cua_so_acr_do_nhay, function(cs_ngay) {
      nen <- acr_day %>% filter(abs(t) * 365.25 <= cs_ngay) %>% group_by(ma_nc) %>% slice_min(abs(t), n = 1, with_ties = FALSE) %>%
        ungroup() %>% select(ma_nc, acr_nen = acr)
      b <- d_mm %>% inner_join(nen, by = "ma_nc") %>% filter(acr_nen < PT$nguong_acr) %>% left_join(t_cuoi_k, by = "ma_nc") %>%
        mutate(kA = as.numeric(as.Date(ckd_xac_nhan_A) - ngay_t0) / 365.25, kB = as.numeric(as.Date(ckd_xac_nhan_B) - ngay_t0) / 365.25,
               bcA = !is.na(kA) & kA > 0, bcB = !is.na(kB) & kB > 0, tc = pmax(coalesce(t_cuoi_k, t_cuoi), t_cuoi),
               tgA = ifelse(bcA, kA, tc), tgB = ifelse(bcB, kB, tc))
      tom_bc(b, paste0("KDIGO đầy đủ, ACR nền trong ± ", cs_ngay, " ngày và < ", PT$nguong_acr, " mg/g"))
    })
  }

  # (3) định nghĩa bối cảnh cấp tính khác (giữ nguyên nhóm và t0): (a) chính; (b) chặt hơn; (c) không loại lần đo nào
  y_nghia <- function(d_chuoi, ten) {
    d_chuoi <- filter(d_chuoi, ma_nc %in% ids_mm)
    b <- bien_co_tu_chuoi(d_chuoi)
    f <- khop_lmm(d_chuoi, CT1)
    tom_bc(b, ten) %>% mutate(
      do_doc_M1 = if (is.null(f)) NA_real_ else round(nlme::fixef(f)[["t"]], 3),
      sigma_eps_M1 = if (is.null(f)) NA_real_ else round(f$sigma, 3))
  }
  ds_cap <- list(y_nghia(dl, "Bối cảnh cấp tính: định nghĩa chính"))
  if (!is.null(xnd)) {
    ngay_chat <- xnd %>% filter(ma_chuan %in% PT$xn_cap_tinh_chat) %>% distinct(ma_nc, ngay_mau) %>% mutate(chat = TRUE)
    cs_chat <- cs %>% left_join(ngay_chat, by = c("ma_nc", "ngay_mau")) %>% mutate(chat = coalesce(chat, FALSE))
    ds_cap[[2]] <- y_nghia(lam_chuoi(la_dung(cs$dung_cho_bien_co) & !cs_chat$chat),
                           "Chặt hơn: thêm mọi ngày có chỉ định CRP, procalcitonin, troponin, NT-proBNP")
  }
  ds_cap[[length(ds_cap) + 1]] <- y_nghia(lam_chuoi(rep(TRUE, nrow(cs))), "Không loại lần đo nào")
  bang_10$c_cap_tinh <- bind_rows(ds_cap)

  # (4) độ dài xác nhận ℓ khác: số biến cố và độ trễ từ lần bất thường đầu đến lúc xác nhận (Định lý xác nhận nhầm, ý (c))
  dm_mm <- filter(dl, ma_nc %in% ids_mm)
  bang_10$d_khoang_xac_nhan <- map_dfr(PT$khoang_xac_nhan_do_nhay, function(kk) {
    b <- bien_co_tu_chuoi(dm_mm, kk)
    tom_bc(b, paste0("ℓ = ", kk, " ngày")) %>% mutate(
      do_tre_A_ngay_trung_vi = round(median((b$tA - b$t_bt_dau)[b$bcA]) * 365.25, 0),
      do_tre_B_ngay_trung_vi = round(median((b$tB - b$t_bt_dau)[b$bcB]) * 365.25, 0))
  }) %>% mutate(khop_voi_pipeline_khi_l90 = ifelse(grepl("= 90 ", phan_tich), paste0("pipeline: A = ", sum(d_mm$bcA),
                                                                                     ", B = ", sum(d_mm$bcB)), ""))

  # (5) bỏ người có eGFR tại t0 từ c đến dưới c + 5 (bỏ phần phân biệt "cơ học")
  bang_10$e_bo_sat_nguong <- kq_bn %>% filter(mo_hinh == "M2", egfr_t0 >= C0 + 5) %>% group_by(s) %>%
    group_modify(~ danh_gia_moc(.x, "A", .y$s)) %>% ungroup() %>% lam_tron()

  # (7) quy tắc B có giới hạn: hai lần bất thường cách nhau từ ℓ đến 365 ngày (thêm theo nhận xét)
  bc365 <- dm_mm %>% arrange(ma_nc, t) %>% group_by(ma_nc) %>% summarise(
    tB365 = xac_nhan(round(t * 365.25), egfr < C0, L_XN, TRUE, PT$cua_so_toi_da_B_ngay) / 365.25,
    t_bt_dau = if (any(egfr < C0)) min(t[egfr < C0]) else NA_real_, t_cuoi = max(t), .groups = "drop") %>%
    mutate(bc = !is.na(tB365), tg = ifelse(bc, tB365, t_cuoi))
  b90 <- bien_co_tu_chuoi(dm_mm)
  bang_10$g_quy_tac_B_365 <- tibble(
    phan_tich = c("Quy tắc A (chính)", "Quy tắc B (không giới hạn)", paste0("Quy tắc B, hai lần bất thường cách nhau ", L_XN, "–", PT$cua_so_toi_da_B_ngay, " ngày")),
    so_bien_co = c(sum(b90$bcA), sum(b90$bcB), sum(bc365$bc)),
    ty_suat_100nn = round(c(ty_suat(b90$tgA, b90$bcA), ty_suat(b90$tgB, b90$bcB), ty_suat(bc365$tg, bc365$bc)), 2),
    tich_luy_2nam = c(km(b90$tgA, b90$bcA)[2], km(b90$tgB, b90$bcB)[2], km(bc365$tg, bc365$bc)[2]),
    do_tre_trung_vi_ngay = c(round(median((b90$tA - b90$t_bt_dau)[b90$bcA]) * 365.25),
                             round(median((b90$tB - b90$t_bt_dau)[b90$bcB]) * 365.25),
                             round(median((bc365$tB365 - bc365$t_bt_dau)[bc365$bc]) * 365.25)))

  # (6) đồng biến trong ± 90 ngày thay vì ± 365 ngày (chỉ ảnh hưởng mô tả)
  k90 <- PT$cua_so_dong_bien_do_nhay
  db90 <- tibble(ma_nc = ids_mm) %>% left_join(gan_t0(lk, "bmi", k90), by = "ma_nc") %>%
    left_join(gan_t0(lk, "ha_tam_thu", k90), by = "ma_nc") %>% left_join(thuoc_quanh(k90), by = "ma_nc") %>%
    mutate(across(all_of(NHOM_THUOC), ~ coalesce(.x, FALSE)), uc_raas = acei | arb | arni)
  dong <- function(d) c(`Có BMI, n (%)` = mo_ta_nhi(!is.na(d$bmi)), `Có huyết áp tâm thu, n (%)` = mo_ta_nhi(!is.na(d$ha_tam_thu)),
                        `Ức chế RAAS, n (%)` = mo_ta_nhi(d$uc_raas), `SGLT2i, n (%)` = mo_ta_nhi(d$sglt2i),
                        `GLP-1 RA, n (%)` = mo_ta_nhi(d$glp1ra), `Metformin, n (%)` = mo_ta_nhi(d$metformin),
                        `Insulin, n (%)` = mo_ta_nhi(d$insulin), `Statin, n (%)` = mo_ta_nhi(d$statin))
  bang_10$f_dong_bien <- tibble(dac_diem = names(dong(d_mm)), cua_so_365_ngay = dong(d_mm), cua_so_90_ngay = dong(db90))
}

# ---- 8. khoảng tin cậy cho π và cho số biến cố kỳ vọng (phương pháp delta) ---------------------
# Định lý "khoảng tin cậy cho nguy cơ" và Hệ quả "khoảng tin cậy cho số biến cố kỳ vọng" (mục 2.6).
# Mô hình: M2 khớp trên toàn bộ nhóm phân tích dọc (không kiểm định chéo).
message("[8/10] Khoảng tin cậy cho π (phương pháp delta) ...")
ktc_kq <- tryCatch({
  m_ktc <- tryCatch(nlme::lme(fixed = CT2, random = ~ t | ma_nc, data = dd, method = "REML", na.action = na.omit,
                              control = nlme::lmeControl(maxIter = 200, msMaxIter = 200, returnObject = TRUE)),
                    error = function(e) NULL)
  if (is.null(m_ktc) || !is.matrix(m_ktc$apVar)) m_ktc <- m2
  q_k <- ncol(as.matrix(nlme::getVarCov(m_ktc)))
  eta_tu_fit <- function(f) {
    D <- as.matrix(nlme::getVarCov(f)); sdv <- sqrt(diag(D))
    v <- if (ncol(D) == 2) { r <- D[1, 2] / prod(sdv); c(log(sdv), log((1 + r) / (1 - r))) } else log(sdv)
    c(nlme::fixef(f), v, log(f$sigma))
  }
  b_hat <- nlme::fixef(m_ktc); eta_hat <- eta_tu_fit(m_ktc); p_b <- length(b_hat); d_eta <- length(eta_hat)
  S_hat <- matrix(0, d_eta, d_eta); S_hat[1:p_b, 1:p_b] <- as.matrix(vcov(m_ktc))
  cach_tinh_S <- "apVar của nlme (nghịch đảo ma trận thông tin quan sát của REML)"
  if (is.matrix(m_ktc$apVar)) S_hat[(p_b + 1):d_eta, (p_b + 1):d_eta] <- m_ktc$apVar else {
    message("      nlme không tính được apVar -> bootstrap tham số (200 lần khớp, vài phút) ...")
    cach_tinh_S <- "bootstrap tham số, 200 lần"
    D_hat <- as.matrix(nlme::getVarCov(m_ktc)); X_all <- model.matrix(CT2, dd); ids_d <- unique(dd$ma_nc)
    E_boot <- t(replicate(200, {
      b_ng <- MASS::mvrnorm(length(ids_d), rep(0, q_k), D_hat); rownames(b_ng) <- ids_d
      Zb <- if (q_k == 2) b_ng[dd$ma_nc, 1] + b_ng[dd$ma_nc, 2] * dd$t else b_ng[dd$ma_nc, 1]
      db <- dd; db$egfr <- drop(X_all %*% b_hat) + Zb + rnorm(nrow(dd), 0, m_ktc$sigma)
      fb <- tryCatch(nlme::lme(fixed = CT2, random = ~ t | ma_nc, data = db, method = "REML",
                               control = nlme::lmeControl(maxIter = 200, msMaxIter = 200, returnObject = TRUE)), error = function(e) NULL)
      if (is.null(fb)) rep(NA_real_, d_eta) else eta_tu_fit(fb) }))
    S_hat[(p_b + 1):d_eta, (p_b + 1):d_eta] <- cov(E_boot[, (p_b + 1):d_eta], use = "complete.obs")
  }
  Vbeta_hat <- as.matrix(vcov(m_ktc))
  mt_tu_eta <- function(eta) {
    b <- setNames(eta[1:p_b], names(b_hat)); v <- eta[(p_b + 1):d_eta]
    if (q_k == 2) { sd0 <- exp(v[1]); sd1 <- exp(v[2]); r <- tanh(v[3] / 2)
      D <- matrix(c(sd0^2, r * sd0 * sd1, r * sd0 * sd1, sd1^2), 2) } else D <- matrix(exp(2 * v[1]), 1)
    list(b = b, D = D, s2 = exp(2 * v[length(v)]), Vbeta = Vbeta_hat, tq = c(range = NA_real_, nugget = NA_real_))
  }
  lg <- function(p) qlogis(min(max(p, 1e-12), 1 - 1e-12))
  pi_tai <- function(eta, x0, cu, s) pi_tsao(hau_nghiem(mt_tu_eta(eta), x0, cu$t, cu$egfr), s)
  kq_k <- list()
  for (id in ids) {
    di <- filter(dm, ma_nc == id); x0 <- di[1, c("tuoi_c", "nu")]; bi <- bn[bn$ma_nc == id, ]
    for (s in PT$moc_s) {
      if (!is.na(bi$tA) && bi$tA <= s + 1e-9) next
      if (bi$t_cuoi <= s + 1e-9) next
      cu <- filter(di, t <= s + 1e-9); if (!nrow(cu)) next; p0 <- pi_tai(eta_hat, x0, cu, s)
      g <- vapply(seq_len(d_eta), function(k) {
        h <- 1e-4 * max(1, abs(eta_hat[k])); ep <- eta_hat; em <- eta_hat; ep[k] <- ep[k] + h; em[k] <- em[k] - h
        (lg(pi_tai(ep, x0, cu, s)[["pi"]]) - lg(pi_tai(em, x0, cu, s)[["pi"]])) / (2 * h) }, 0)
      pp <- p0[["pi"]]; se <- sqrt(drop(t(g) %*% S_hat %*% g))
      kq_k[[length(kq_k) + 1]] <- list(s = s, pi = pp, lo = plogis(lg(pp) - 1.96 * se), hi = plogis(lg(pp) + 1.96 * se),
                                       gp = pp * (1 - pp) * g, tA = coalesce(bi$tA, Inf), t_cuoi = bi$t_cuoi, cat = p0[["cat"]])
    }
  }
  moc_k <- vapply(kq_k, `[[`, 0, "s")
  bang_ktc <- map_dfr(PT$moc_s, function(s) {
    L <- kq_k[moc_k == s]
    pi_ <- vapply(L, `[[`, 0, "pi"); lo <- vapply(L, `[[`, 0, "lo"); hi <- vapply(L, `[[`, 0, "hi")
    gE <- Reduce(`+`, lapply(L, `[[`, "gp")); E <- sum(pi_); seE <- sqrt(drop(t(gE) %*% S_hat %*% gE))
    cb <- chuan_bi_moc(vapply(L, `[[`, 0, "tA"), vapply(L, `[[`, 0, "t_cuoi"), s)
    oe <- cb$nguy_co_km / mean(pi_); se_tong <- sqrt(cb$se_log^2 + (seE / E)^2)
    rong <- hi - lo; lon <- pi_ >= 0.05
    tibble(s = s, so_nguoi = length(L), E = E, E_ktc = paste0(f1(E * exp(-1.96 * seE / E), 2), "–", f1(E * exp(1.96 * seE / E), 2)),
           se_E_tham_so = seE, can_E = sqrt(E), ti_so_seE_canE = seE / sqrt(E),
           nguy_co_KM = cb$nguy_co_km, OE_KM = oe,
           OE_KM_ktc_KM_va_tham_so = paste0(f1(oe * exp(-1.96 * se_tong), 2), "–", f1(oe * exp(1.96 * se_tong), 2)),
           p_OE_KM = 2 * pnorm(-abs(log(oe) / se_tong)),
           trung_vi_pi = median(pi_), trung_vi_do_rong = median(rong),
           do_rong_p25_p75 = paste0(signif(quantile(rong, .25), 3), "–", signif(quantile(rong, .75), 3)),
           so_pi_tu_5pt = sum(lon), trung_vi_do_rong_khi_pi_tu_5pt = if (any(lon)) median(rong[lon]) else NA_real_,
           so_ktc_rong_hon_0.1 = sum(rong > 0.1))
  }) %>% lam_tron()
  list(bang = bang_ktc, ghi_chu = c(
    paste0("M2 khớp trên toàn bộ nhóm phân tích dọc: ", m_ktc$dims$ngrps[[1]], " người, ", m_ktc$dims$N, " lần đo; d = ", d_eta, " tham số"),
    paste0("Hiệp phương sai của tham số phương sai: ", cach_tinh_S),
    "OE_KM_ktc_KM_va_tham_so: KTC 95% của O/E tính cả dao động của ước lượng Kaplan–Meier và sai số của E do ước lượng tham số (thang log)"))
}, error = function(e) list(bang = tibble(loi = conditionMessage(e)), ghi_chu = "Lỗi khi tính khoảng tin cậy"))

# ---- 9. các con số bổ sung theo nhận xét của người hướng dẫn -------------------------------------
message("[9/10] Các con số bổ sung ...")
bo_sung <- list()
an_toan <- function(ten, expr) bo_sung[[ten]] <<- tryCatch(expr, error = function(e) tibble(loi = conditionMessage(e)))
# (a) tỷ lệ kỳ vọng đã mắc thật tại t0 trong nhóm mới mắc: trung bình P(m_i(0) < c | Y_i1), M2 nhóm dọc
an_toan("a_da_mac_that_tai_t0", {
  mt2 <- tham_so_mh(m2)
  p0 <- map_dbl(ids, function(id) { di <- filter(dm, ma_nc == id); x0 <- di[1, c("tuoi_c", "nu")]
    ps <- hau_nghiem(mt2, x0, di$t[1], di$egfr[1]); m <- m_that(ps, 0); pnorm((C0 - m$mu[1]) / sqrt(m$S[1, 1])) })
  tibble(chi_tieu = "Trung bình P(m_i(0) < c | Y_i1) trong nhóm mới mắc, M2 nhóm dọc (%)", gia_tri = round(100 * mean(p0), 2))
})
# (b) người có ít nhất một lần eGFR < c nhưng không được xác nhận: có lần đo sau đó trở lại ≥ c, hay hết theo dõi
an_toan("b_khong_duoc_xac_nhan", {
  x <- dm %>% arrange(ma_nc, t) %>% group_by(ma_nc) %>% summarise(
    co_duoi = any(egfr < C0), t_dau = if (any(egfr < C0)) min(t[egfr < C0]) else NA_real_,
    tro_lai = any(egfr >= C0 & t > min(c(t[egfr < C0], Inf))),
    co_do_sau = any(t > min(c(t[egfr < C0], Inf))), .groups = "drop") %>%
    inner_join(select(d_mm, ma_nc, bcA, bcB), by = "ma_nc") %>% filter(co_duoi)
  bind_rows(lapply(c("A", "B"), function(qt) { y <- x[!x[[paste0("bc", qt)]], ]
    tibble(quy_tac = qt, co_it_nhat_1_lan_duoi_c = nrow(x), khong_duoc_xac_nhan = nrow(y),
           co_lan_do_sau_tro_lai_tu_c = sum(y$tro_lai),
           khong_tro_lai_va_con_lan_do_sau = sum(!y$tro_lai & y$co_do_sau),
           khong_con_lan_do_nao_sau = sum(!y$co_do_sau)) }))
})
# (c) biến cố phụ của mục 3.4.5, trên nhóm mới mắc (quy tắc A: hai lần thỏa điều kiện cách nhau ≥ ℓ ngày, không xen lần không thỏa)
an_toan("c_bien_co_phu", {
  dd_e <- dm %>% arrange(ma_nc, t)                # dm đã có cột egfr_t0
  dem <- function(f) sum(dd_e %>% group_by(ma_nc) %>% summarise(x = !is.na(xac_nhan(round(t * 365.25), f(egfr, egfr_t0))), .groups = "drop") %>% pull(x))
  acr_d <- cs %>% filter(la_dung(dung_cho_bien_co), !is.na(acr), !is.na(t_nam), t_nam >= 0, ma_nc %in% ids_mm) %>% arrange(ma_nc, t_nam)
  n_acr <- sum(acr_d %>% group_by(ma_nc) %>% summarise(x = !is.na(xac_nhan(round(t_nam * 365.25), acr >= PT$nguong_acr)), .groups = "drop") %>% pull(x))
  ma_loc <- "^(Z99\\.?2|Z49|N18\\.?6|Z94\\.?0|T86\\.?1)"
  n_loc <- n_distinct(lech_t0(cd) %>% filter(ma_nc %in% ids_mm, lech >= 0, str_detect(icd, ma_loc)) %>% pull(ma_nc))
  tibble(bien_co = c("eGFR giảm ≥ 40% so với t0, kéo dài", "eGFR < 15, kéo dài", "eGFR < 30, kéo dài",
                     paste0("ACR ≥ ", PT$nguong_acr, " mg/g, kéo dài (người có ≥ 2 lần ACR)"),
                     "Mã lọc máu/ghép thận sau t0 (Z99.2, Z49, N18.6, Z94.0, T86.1)", "Tử vong"),
         so_nguoi = c(dem(function(e, e0) e <= 0.6 * e0), dem(function(e, e0) e < 15), dem(function(e, e0) e < 30),
                      n_acr, n_loc, NA),
         ghi_chu = c("", "", "", paste0("số người có ≥ 2 lần ACR: ", sum(table(acr_d$ma_nc) >= 2)), "",
                     "không xác định được từ hồ sơ của một bệnh viện"))
})
# (d) thuốc: mẫu số là người có đơn thuốc trong ± 1 năm quanh t0 (tách "không được kê" khỏi "không có dữ liệu")
an_toan("d_thuoc_mau_so", {
  co_don <- filter(d_mm, thuoc_quanh_t0)
  tibble(thuoc = c("Có đơn thuốc trong ± 1 năm quanh t0", "Ức chế RAAS", "SGLT2i", "GLP-1 RA", "Metformin", "Insulin",
                   "Sulfonylurea", "DPP-4i", "Statin"),
         n = c(nrow(co_don), sum(co_don$uc_raas), sum(co_don$sglt2i), sum(co_don$glp1ra), sum(co_don$metformin),
               sum(co_don$insulin), sum(co_don$sulfonylurea), sum(co_don$dpp4i), sum(co_don$statin)),
         phan_tram = round(100 * n / c(nrow(d_mm), rep(max(1, nrow(co_don)), 8)), 1),
         mau_so = c(nrow(d_mm), rep(nrow(co_don), 8)))
})
# (e) làm tròn huyết áp tâm thu: tỷ lệ giá trị chia hết cho 10 (mọi lượt khám của nhóm mới mắc)
an_toan("e_huyet_ap", {
  ha <- lk %>% filter(ma_nc %in% ids_mm, !is.na(ha_tam_thu)) %>% pull(ha_tam_thu)
  tibble(so_gia_tri = length(ha), ty_le_chia_het_cho_10 = round(100 * mean(ha %% 10 == 0), 1),
         ty_le_bang_130 = round(100 * mean(ha == 130), 1), ty_le_bang_120 = round(100 * mean(ha == 120), 1))
})
# (f) báo cáo kiểm tra chất lượng của quy trình xử lý: số dòng theo loại vấn đề (chỉ số đếm)
an_toan("f_kiem_tra_chat_luong", {
  f_qc <- file.path(PT$thu_muc_vao, "kiem_tra_chat_luong.csv")
  if (!file.exists(f_qc)) stop("không thấy ", f_qc)
  read_csv(f_qc, show_col_types = FALSE, progress = FALSE) %>% count(van_de, name = "so_dong") %>% arrange(desc(so_dong))
})
# (g) điều kiện chính quy kiểm tra trên đúng mô hình dự báo (M2 nhóm dọc)
an_toan("g_D_cua_M2", {
  D <- as.matrix(nlme::getVarCov(m2))
  tibble(sd_he_so_chan = sqrt(D[1, 1]), sd_do_doc = if (ncol(D) > 1) sqrt(D[2, 2]) else NA_real_,
         tuong_quan = if (ncol(D) > 1) D[1, 2] / sqrt(D[1, 1] * D[2, 2]) else NA_real_,
         tri_rieng_nho_nhat = min(eigen(D, only.values = TRUE)$values), sigma = m2$sigma) %>% lam_tron()
})
# (h) theo dõi trong nhóm mới mắc, để so với mô phỏng
an_toan("h_theo_doi", tibble(trung_vi_nam = median(d_mm$t_cuoi), q1 = quantile(d_mm$t_cuoi, .25), q3 = quantile(d_mm$t_cuoi, .75),
                             km_1nam_A = km(d_mm$tgA, d_mm$bcA)[1], km_2nam_A = km(d_mm$tgA, d_mm$bcA)[2],
                             ty_suat_A = round(ty_suat(d_mm$tgA, d_mm$bcA), 2)) %>% lam_tron())

# ---- 10. hình ------------------------------------------------------------------
message("[10] Hình vẽ và ghi kết quả ...")
co_td <- isTRUE(PT$tieu_de_hinh)
td <- function(x) if (co_td) x else ""                      # tiêu đề hình (bỏ khi chèn vào luận văn)
ve <- function(ten, expr, rong = 1600, cao = 1100) {
  png(file.path(PT$thu_muc_ra, ten), width = rong, height = cao, res = 160); on.exit(dev.off())
  par(mar = c(4.5, 4.5, if (co_td) 3.5 else 1.2, 1)); expr
}
ve("hinh_1_quy_dao_egfr.png", {      # dạng tổng hợp (không vẽ từng người): trung vị và khoảng tứ phân vị theo khoảng 6 tháng
  dmx <- dm %>% left_join(select(d_mm, ma_nc, bcA), by = "ma_nc") %>% mutate(khoang = floor(t / 0.5) * 0.5 + 0.25)
  tk <- dmx %>% group_by(bcA, khoang) %>%
    summarise(n_nguoi = n_distinct(ma_nc), tv = median(egfr), q1 = quantile(egfr, .25), q3 = quantile(egfr, .75), .groups = "drop") %>%
    filter(n_nguoi >= 5)                           # chỉ vẽ ô có ít nhất 5 người
  plot(NA, xlim = c(0, max(tk$khoang) + 0.25), ylim = range(c(tk$q1, tk$q3, C0)), xlab = "Năm kể từ t0",
       ylab = "eGFR (mL/phút/1,73 m²)", main = td("Quỹ đạo eGFR — nhóm tiên lượng mới mắc (trung vị, tứ phân vị)"))
  for (g in c(FALSE, TRUE)) { x <- filter(tk, bcA == g); if (!nrow(x)) next
    mau <- if (g) "#C0392B" else "#1F618D"
    polygon(c(x$khoang, rev(x$khoang)), c(x$q1, rev(x$q3)), col = adjustcolor(mau, .18), border = NA)
    lines(x$khoang, x$tv, col = mau, lwd = 2, type = "b", pch = 16) }
  abline(h = C0, lty = 2)
  legend("bottomleft", c("Có biến cố (quy tắc A)", "Không có biến cố"), col = c("#C0392B", "#1F618D"), lwd = 2, pch = 16, bty = "n")
})
ve("hinh_2_kaplan_meier.png", {
  d <- filter(d_mm, tgA > 0)
  fA <- survival::survfit(survival::Surv(tgA, bcA) ~ 1, data = d); fB <- survival::survfit(survival::Surv(tgB, bcB) ~ 1, data = d)
  x_max <- max(c(fA$time[fA$n.risk >= 10], 0.5))            # chỉ vẽ đến khi còn ≥ 10 người ở nguy cơ
  plot(fA, fun = "event", conf.int = FALSE, col = "#1F618D", lwd = 2, xlab = "Năm kể từ t0 (đến khi còn ≥ 10 người ở nguy cơ)",
       xlim = c(0, x_max), ylab = "Tích lũy biến cố eGFR < c kéo dài", main = td("T_obs theo hai quy tắc xác nhận"),
       ylim = c(0, max(0.05, 1.3 * max(1 - fB$surv[fB$time <= x_max]))))
  lines(fB, fun = "event", conf.int = FALSE, col = "#CA6F1E", lwd = 2, lty = 2)
  legend("topleft", c("Quy tắc A", "Quy tắc B"), col = c("#1F618D", "#CA6F1E"), lwd = 2, lty = 1:2, bty = "n")
})
ve("hinh_3_du_bao_vs_quan_sat.png", {
  d <- filter(kq_do, mo_hinh == "M2")
  plot(d$du_doan, d$egfr, pch = 16, col = adjustcolor("#1F618D", .45), xlab = "eGFR dự báo (mô hình M2)",
       ylab = "eGFR quan sát", main = td(paste0("Dự báo eGFR trong (s, s+", w, "] năm — kiểm định chéo")))
  abline(0, 1, lty = 2); abline(h = C0, v = C0, col = "grey70")
})
ve("hinh_4_vi_du_du_bao_dong.png", {   # bốn người bệnh GIẢ LẬP từ mô hình M2 (nhóm dọc) — không phải người bệnh thật
  set.seed(PT$hat_giong + 4)
  mt <- tham_so_mh(m2); s <- 1; q <- ncol(mt$D)
  kb <- list(list(tuoi = 70, nu = 0, b = c(-8, -4.0)), list(tuoi = 58, nu = 1, b = c(12, 0.5)),
             list(tuoi = 66, nu = 1, b = c(-13, 0.0)), list(tuoi = 75, nu = 0, b = c(-2, -2.0)))
  par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1), oma = c(2, 0, 0, 0))
  for (j in seq_along(kb)) {
    x0 <- data.frame(tuoi_c = (kb[[j]]$tuoi - 65) / 10, nu = kb[[j]]$nu)
    tt <- seq(0, 2, by = 4.6 / 12); tk <- thiet_ke(tt, x0)
    m_t <- drop(tk$X %*% mt$b + tk$Z[, seq_len(q), drop = FALSE] %*% kb[[j]]$b[seq_len(q)])
    repeat { y <- m_t + rnorm(length(tt), 0, sqrt(mt$s2)); if (y[1] >= C0) break }   # như người thuộc nhóm mới mắc
    cu <- tt <= s + 1e-9
    ps <- hau_nghiem(mt, x0, tt[cu], y[cu])
    lu <- seq(0, s + w, length.out = 60); dp <- m_that(ps, lu); sdv <- sqrt(diag(dp$S))
    plot(tt, y, pch = ifelse(cu, 16, 1), xlim = c(0, max(s + w, tt)),
         ylim = range(c(y, dp$mu - 2 * sdv, dp$mu + 2 * sdv, C0)), xlab = "Năm", ylab = "eGFR",
         main = paste0("Người giả lập ", LETTERS[j], " (", kb[[j]]$tuoi, " tuổi, ", if (kb[[j]]$nu == 1) "nữ" else "nam",
                       "): π(", s, ", ", w, ") = ", f1(pi_tsao(ps, s)[["pi"]], 2)), cex.main = .9)
    polygon(c(lu, rev(lu)), c(dp$mu - 1.96 * sdv, rev(dp$mu + 1.96 * sdv)), col = adjustcolor("#1F618D", .15), border = NA)
    lines(lu, dp$mu, col = "#1F618D", lwd = 2); abline(h = C0, lty = 2); abline(v = s, col = "grey60", lty = 3)
  }
  mtext(paste0("Người bệnh giả lập từ mô hình M2. Chấm đặc: dữ liệu đến mốc s = ", s, " năm; chấm rỗng: giá trị sau đó"),
        side = 1, outer = TRUE, line = 0.5, cex = .8)
}, rong = 1800, cao = 1400)
ve("hinh_5_quan_sat_vs_ky_vong.png", {      # mô hình chính M2 (nhóm dọc), từng mốc
  d <- filter(bang_6, mo_hinh == "M2") %>% arrange(s); dp <- bang_6p %>% arrange(s)
  M <- rbind(`Ước lượng KM` = d$so_bien_co_KM, `Kỳ vọng theo π` = d$ky_vong_pi,
             `Quan sát` = dp$quan_sat, `Kỳ vọng theo π^obs` = dp$ky_vong_pi_obs)
  mau <- c("#2C3E50", "#F5B041", "#7F8C8D", "#5DADE2")
  barplot(M, beside = TRUE, names.arg = paste0("s = ", d$s), col = mau, border = NA, ylim = c(0, 1.3 * max(M, 1)),
          ylab = paste0("Số biến cố trong (s, s+", w, "]"), main = td("Biến cố quan sát so với kỳ vọng theo mô hình M2"))
  legend("top", rownames(M), fill = mau, border = NA, bty = "n", horiz = TRUE, cex = .8)
})
if (!is.null(zph)) try(ve("hinh_6_schoenfeld.png", {     # ít biến cố có thể làm đường trơn không khớp được → bỏ qua hình
  plot(zph, resid = TRUE, se = TRUE, df = min(4, max(2, f_cox$nevent - 2)), col = "#1F618D", lwd = 2,
       xlab = "Thời gian (biến đổi Kaplan–Meier)", ylab = "Hệ số theo thời gian, eGFR t0 (mỗi 10)",
       main = td(paste0("Phần dư Schoenfeld — p = ", f1(zph$table[1, "p"], 3))))
  abline(h = coef(f_cox), lty = 2, col = "#C0392B")
}), silent = TRUE)
ve("hinh_7_qq_gia_thiet_chuan.png", {
  par(mfrow = c(1, if (ncol(re2) > 1) 3 else 2), mar = c(4, 4, 2.5, 1))
  qqnorm(phan_du, main = "Phần dư chuẩn hóa (M2)", xlab = "Phân vị chuẩn lý thuyết", ylab = "Phân vị mẫu", pch = 16, col = adjustcolor("#1F618D", .5)); qqline(phan_du, lty = 2)
  qqnorm(re2[, 1], main = "BLUP hệ số chặn b0 (M2)", xlab = "Phân vị chuẩn lý thuyết", ylab = "Phân vị mẫu", pch = 16, col = adjustcolor("#1F618D", .6)); qqline(re2[, 1], lty = 2)
  if (ncol(re2) > 1) { qqnorm(re2[, 2], main = "BLUP độ dốc b1 (M2)", xlab = "Phân vị chuẩn lý thuyết", ylab = "Phân vị mẫu", pch = 16, col = adjustcolor("#1F618D", .6)); qqline(re2[, 2], lty = 2) }
}, rong = 2100, cao = 800)

# ---- xuất ---------------------------------------------------------------------
ra <- c(list(bang_1_dac_diem_nen = bang_1, bang_2_bien_co = bang_2, bang_2b_theo_egfr_t0 = bang_2b,
             bang_3_he_so_mo_hinh = bang_3, bang_4_tham_so_ngau_nhien = bang_4, bang_5_du_bao_egfr = bang_5,
             bang_6_du_bao_bien_co = bang_6, bang_6p_pi_obs = bang_6p, bang_7_cox_schoenfeld = bang_7,
             bang_8_kiem_tra_gia_thiet = bang_8, bang_9_ktc_pi = ktc_kq$bang, bang_9h_hoi_tu = hoi_tu),
        setNames(bang_10, paste0("bang_10", names(bang_10))),
        setNames(bo_sung, paste0("bang_11", names(bo_sung))))
for (nm in names(ra)) write_excel_csv(ra[[nm]], file.path(PT$thu_muc_ra, paste0(nm, ".csv")))
write_excel_csv(kq_bn, file.path(PT$thu_muc_ra, "du_bao_chi_tiet.csv"))
writexl::write_xlsx(setNames(ra, substr(names(ra), 1, 31)), file.path(PT$thu_muc_ra, "ket_qua_phan_tich.xlsx"))

dong <- character()
ghi <- function(...) dong <<- c(dong, paste0(...))
in_bang <- function(df) { cu <- options(width = 400); on.exit(options(cu))
  dong <<- c(dong, paste0("  ", capture.output(print(as.data.frame(df), row.names = FALSE)))) }
ghi("===== TÓM TẮT PHÂN TÍCH (chỉ có số tổng hợp) — PHIÊN BẢN 2: khớp trên nhóm dọc, đánh giá KM/IPCW từng mốc =====")
ghi("c = ", C0, "; ℓ = ", L_XN, " ngày; mốc s = ", paste(PT$moc_s, collapse = ", "), "; w = ", w,
    " năm; kiểm định chéo ", PT$so_phan_cv, " phần; R = ", PT$so_mo_phong, " lần rút; bootstrap ", PT$so_bootstrap, " lần")
ghi("Phiên bản R: ", R.version.string, "; gói: ", paste0(goi, " ", vapply(goi, function(p) as.character(packageVersion(p)), ""), collapse = ", "))
ghi("\n--- Bảng 1. Đặc điểm nền ---"); in_bang(bang_1)
ghi("\n--- Bảng 2. Biến cố quan sát (nhóm mới mắc) ---"); in_bang(bang_2)
ghi("\n--- Bảng 2b. Theo nhóm eGFR tại t0 ---"); in_bang(bang_2b)
ghi("\n--- Bảng 3. Hệ số cố định ---"); in_bang(select(bang_3, mo_hinh, he_so, uoc_luong, ktc_duoi, ktc_tren, p, so_bn, so_lan_do))
ghi("\n--- Bảng 4. Tham số ngẫu nhiên (sigma_eps = độ lệch chuẩn dao động trong cùng người) ---"); in_bang(bang_4)
ghi("\n--- Bảng 5. Dự báo eGFR trong (s, s+w]; chenh = mô hình − giá trị gần nhất, KTC 95% bootstrap theo bệnh nhân ---"); in_bang(bang_5)
ghi("\n--- Bảng 6. Dự báo biến cố T_obs (quy tắc A) trong (s, s+w], từng mốc, toàn bộ tập nguy cơ ---")
ghi("  (M2, M2s: khớp trên nhóm dọc [chính]; M2_mm: khớp trên nhóm mới mắc [cách cũ]. nguy_co_KM: Kaplan–Meier; OE_KM = nguy_co_KM / trung bình π;")
ghi("   AUC, Brier, IPA theo IPCW, KTC bootstrap; OE_cu_bi_chech: cách đánh giá cũ trên người biết tình trạng — chỉ để so sánh)")
in_bang(bang_6)
ghi("\n--- Bảng 6p. π^obs (mô hình M2): so trực tiếp với biến cố quan sát trên toàn tập nguy cơ ---"); in_bang(bang_6p)
ghi("\n--- Bảng 7. Cox khám phá và kiểm định Schoenfeld ---"); in_bang(bang_7)
ghi("\n--- Bảng 8. Kiểm tra giả thiết ---"); in_bang(bang_8)
ghi("  (độ cong, Bảng 4 dòng M1 — nhóm dọc: t² cố định, spline 3 bậc tự do, hệ số t² ngẫu nhiên; sd hệ số t² ngẫu nhiên = ",
    f1(sd_t2_ngau_nhien, 3), ")")
ghi("\n--- Bảng 9. Khoảng tin cậy cho π và cho số biến cố kỳ vọng E (phương pháp delta), từng mốc ---")
for (g in ktc_kq$ghi_chu) ghi("  ", g)
in_bang(ktc_kq$bang)
ghi("\n--- Bảng 9h. Kiểm định chéo: trạng thái khớp mô hình (số phần trên ", PT$so_phan_cv, ") ---"); in_bang(hoi_tu)
if (length(bang_10)) {
  ghi("\n--- Bảng 10a. Độ nhạy (1): quy tắc B làm định nghĩa chính (M2) ---"); in_bang(bang_10$a_quy_tac_B)
  if (!is.null(bang_10$b_kdigo)) { ghi("\n--- Bảng 10b. Độ nhạy (2): định nghĩa KDIGO đầy đủ ---"); in_bang(bang_10$b_kdigo) }
  ghi("\n--- Bảng 10c. Độ nhạy (3): định nghĩa bối cảnh cấp tính (giữ nguyên nhóm và t0) ---"); in_bang(bang_10$c_cap_tinh)
  ghi("\n--- Bảng 10d. Độ nhạy (4): độ dài xác nhận ℓ ---"); in_bang(bang_10$d_khoang_xac_nhan)
  ghi("\n--- Bảng 10e. Độ nhạy (5): bỏ người có eGFR t0 từ c đến < c+5 (M2) ---"); in_bang(bang_10$e_bo_sat_nguong)
  ghi("\n--- Bảng 10f. Độ nhạy (6): đồng biến trong ± 90 so với ± 365 ngày ---"); in_bang(bang_10$f_dong_bien)
  ghi("\n--- Bảng 10g. Độ nhạy (7): quy tắc B có giới hạn cửa sổ ---"); in_bang(bang_10$g_quy_tac_B_365)
}
for (nm in names(bo_sung)) { ghi("\n--- Bảng 11", nm, " ---"); in_bang(bo_sung[[nm]]) }
writeLines(dong, file.path(PT$thu_muc_ra, "tom_tat_phan_tich.txt"))
if (CHAY_RIENG) {     # chạy riêng phan_tich.R: tự tạo file gửi cho Claude (chay_nhanh.R sẽ tự gộp nếu chạy cả quy trình)
  writeLines(dong, "gui_cho_claude.txt")
  message("\n>>> GỬI CHO CLAUDE file: ", normalizePath("gui_cho_claude.txt"),
          "\n    (chỉ có số tổng hợp; KHÔNG gửi du_bao_chi_tiet.csv)")
  if (.Platform$OS.type == "windows") try(shell.exec(normalizePath("gui_cho_claude.txt")), silent = TRUE)
}
message("Xong. Kết quả phân tích ở: ", normalizePath(PT$thu_muc_ra))
