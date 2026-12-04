# =============================================================================
# chay_pipeline.R — CHẠY FILE NÀY
# Lọc, ghép, làm sạch và ẩn danh dữ liệu bệnh thận mạn ở người đái tháo đường
#
# Cách chạy (RStudio): mở thư mục dự án, sửa phần CẤU HÌNH bên dưới, rồi bấm Source.
# Cách chạy (dòng lệnh): Rscript chay_pipeline.R
# Cài gói một lần:
#   install.packages(c("readxl","pdftools","dplyr","tidyr","stringr","stringi",
#                      "purrr","readr","lubridate","tibble","writexl"))
# =============================================================================

# Trong RStudio: tự đặt thư mục làm việc là thư mục chứa file này
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
  if (nzchar(p)) setwd(dirname(p))
}

# ---------------------------- CẤU HÌNH ---------------------------------------
CAU_HINH <- list(
  # Thư mục chứa file xét nghiệm (.xlsx, tên file = mã bệnh nhân) và bệnh án (.pdf).
  # Có thể để chung một thư mục; chương trình tìm cả thư mục con.
  thu_muc_xet_nghiem = "du_lieu_goc/xet_nghiem",
  thu_muc_benh_an    = "du_lieu_goc/benh_an",

  # Kết quả đã ẩn danh (được chia sẻ cho thầy hướng dẫn)
  thu_muc_dau_ra     = "ket_qua",
  # Khóa nối mã nghiên cứu với mã bệnh nhân thật: KHÔNG chia sẻ, KHÔNG tải lên đâu cả
  thu_muc_khoa       = "khoa_lien_ket_KHONG_CHIA_SE",

  bang_anh_xa_xet_nghiem = "bang_anh_xa_xet_nghiem.csv",
  bang_nhom_thuoc        = "bang_nhom_thuoc.csv",

  hat_giong = 2026,                 # để mã nghiên cứu cố định giữa các lần chạy

  # --- Thời điểm 0 ---
  # "egfr_dau_tien": ngày đầu tiên có eGFR (ngoài bối cảnh cấp tính)
  # "luot_dtd_dau_tien": lượt khám đầu tiên có mã E10–E14
  dinh_nghia_t0  = "egfr_dau_tien",
  cua_so_t0_ngay = 90,              # lấy eGFR/ACR/HbA1c nền gần t0 nhất trong ± số ngày này

  # --- Tiêu chí chọn mẫu ---
  tuoi_toi_thieu        = 18,
  so_lan_egfr_toi_thieu = 2,

  # --- Định nghĩa biến cố (KDIGO) ---
  nguong_egfr          = 60,        # mL/phút/1,73 m²
  nguong_acr           = 30,        # mg/g
  khoang_xac_nhan_ngay = 90,        # "kéo dài trên 3 tháng"
  ty_le_giam_egfr      = 0.40,      # giảm eGFR ≥ 40% so với eGFR tại t0
  khoang_xac_nhan_giam_ngay = 28,   # xác nhận lần giảm sau ≥ 4 tuần

  # --- Bối cảnh cấp tính ---
  so_ngay_khop_luot = 3,            # ghép ngày lấy mẫu với lượt khám trong ± 3 ngày
  xet_nghiem_goi_y_cap_tinh = c("troponin", "crp", "procalcitonin", "nt_probnp"),
  bo_do_cap_tinh_khi_xac_dinh_bien_co = TRUE,

  # --- Ẩn danh ---
  dich_ngay = FALSE,                # TRUE: dịch mọi ngày của mỗi bệnh nhân một khoảng ngẫu nhiên
  bien_do_dich_ngay = 180,          #       (giữ nguyên khoảng cách giữa các lần đo)
  giu_van_ban_tu_do = TRUE,         # FALSE: bỏ lý do khám, quá trình bệnh lý, tiền sử, kết luận siêu âm

  ghi_them_excel = TRUE             # ghi thêm một file tat_ca_bang.xlsx gồm mọi bảng
)
# -----------------------------------------------------------------------------

source("ham_xu_ly.R", encoding = "UTF-8")
ket_qua <- chay_pipeline(CAU_HINH)
