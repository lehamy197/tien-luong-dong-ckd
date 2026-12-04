# =====================================================================
#  kiem_tra_thu_cong_1.R --- Bước 1: chọn ngẫu nhiên 20 người bệnh và tạo bảng
#  đối chiếu dữ liệu đã xử lý với tệp gốc.
#
#  Đặt tệp này cùng thư mục với chay_nhanh.R, mở trong RStudio rồi bấm Source.
#  Bảng tạo ra có MÃ BỆNH NHÂN THẬT nên được lưu trong thư mục khóa
#  (khoa_lien_ket_KHONG_CHIA_SE). KHÔNG gửi bảng này cho ai.
# =====================================================================
THU_MUC_KET_QUA <- "ket_qua"                       # nơi có benh_nhan.csv, chi_so_theo_ngay.csv
THU_MUC_KHOA    <- "khoa_lien_ket_KHONG_CHIA_SE"   # nơi có khoa_lien_ket.csv
SO_NGUOI        <- 20                              # số người bệnh kiểm tra
SO_CREATININ    <- 3                               # số kết quả creatinin kiểm tra mỗi người

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  p <- rstudioapi::getSourceEditorContext()$path
  if (nzchar(p)) setwd(dirname(p))
}
suppressMessages({ library(readr); library(dplyr) })

can_co <- c(file.path(THU_MUC_KET_QUA, c("benh_nhan.csv", "chi_so_theo_ngay.csv")),
            file.path(THU_MUC_KHOA, "khoa_lien_ket.csv"))
thieu <- can_co[!file.exists(can_co)]
if (length(thieu)) stop("Không tìm thấy: ", paste(thieu, collapse = ", "),
                        "\nHãy sửa THU_MUC_KET_QUA hoặc THU_MUC_KHOA ở đầu tệp.")

bn   <- read_csv(can_co[1], show_col_types = FALSE)
cs   <- read_csv(can_co[2], show_col_types = FALSE)
khoa <- read_csv(can_co[3], col_types = cols(ma_bn = "c", ma_nc = "c", dich_ngay = "i"))

set.seed(20261204)   # cố định để lần chạy lại chọn đúng 20 người này
chon <- bn %>% filter(nhom_phan_tich_doc %in% TRUE) %>%
  slice_sample(n = SO_NGUOI) %>%
  mutate(stt = row_number()) %>%
  select(stt, ma_nc, gioi, nam_sinh) %>%
  left_join(khoa, by = "ma_nc")

creat <- cs %>% filter(ma_nc %in% chon$ma_nc, !is.na(creat_mau)) %>%
  group_by(ma_nc) %>% slice_sample(n = SO_CREATININ) %>% ungroup() %>%
  left_join(select(khoa, ma_nc, dich_ngay), by = "ma_nc") %>%
  mutate(ngay_that = as.Date(ngay_mau) - dich_ngay) %>%      # bỏ dịch ngày nếu có
  arrange(ma_nc, ngay_that)

dong <- bind_rows(
  chon %>% transmute(stt, ma_nc, ma_benh_nhan = ma_bn, thu_tu = 1L, muc_kiem_tra = "Giới",
                     gia_tri_trong_du_lieu = recode(gioi, nu = "nữ", nam = "nam")),
  chon %>% transmute(stt, ma_nc, ma_benh_nhan = ma_bn, thu_tu = 2L, muc_kiem_tra = "Năm sinh",
                     gia_tri_trong_du_lieu = as.character(nam_sinh)),
  creat %>% left_join(select(chon, stt, ma_nc, ma_bn), by = "ma_nc") %>%
    group_by(ma_nc) %>% mutate(thu_tu = 2L + row_number()) %>% ungroup() %>%
    transmute(stt, ma_nc, ma_benh_nhan = ma_bn, thu_tu,
              muc_kiem_tra = paste0("Creatinin máu ngày ", format(ngay_that, "%d/%m/%Y")),
              gia_tri_trong_du_lieu = paste0(format(creat_mau, decimal.mark = ","), " µmol/L"))
) %>% arrange(stt, thu_tu) %>% select(-thu_tu) %>%
  mutate(khop = "", ghi_chu = "")

f_ra <- file.path(THU_MUC_KHOA, "kiem_tra_thu_cong.xlsx")
if (requireNamespace("writexl", quietly = TRUE)) {
  writexl::write_xlsx(dong, f_ra)
} else {
  f_ra <- sub("xlsx$", "csv", f_ra); write_excel_csv(dong, f_ra)
}
cat("\nĐã tạo bảng đối chiếu:", normalizePath(f_ra), "\n",
    nrow(dong), "mục cần kiểm tra của", nrow(chon), "người bệnh.\n",
    "Với mỗi dòng: mở tệp gốc của người bệnh (tên tệp chứa ma_benh_nhan),\n",
    "so với cột gia_tri_trong_du_lieu, rồi ghi vào cột khop: C (khớp) hoặc K (không khớp).\n",
    "Nếu K, ghi giá trị trong tệp gốc vào cột ghi_chu. Lưu tệp, rồi chạy kiem_tra_thu_cong_2.R.\n")
if (.Platform$OS.type == "windows") shell.exec(normalizePath(f_ra))
