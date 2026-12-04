# =====================================================================
#  kiem_tra_thu_cong_2.R --- Bước 2: tổng hợp kết quả đối chiếu thủ công.
#  Chạy sau khi đã điền cột "khop" (C/K) trong bảng của bước 1.
#  Tệp ket_qua_kiem_tra_thu_cong.txt chỉ có số đếm, gửi được cho người khác.
# =====================================================================
THU_MUC_KHOA <- "khoa_lien_ket_KHONG_CHIA_SE"

if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  p <- rstudioapi::getSourceEditorContext()$path
  if (nzchar(p)) setwd(dirname(p))
}
suppressMessages({ library(dplyr) })

f_xlsx <- file.path(THU_MUC_KHOA, "kiem_tra_thu_cong.xlsx")
f_csv  <- file.path(THU_MUC_KHOA, "kiem_tra_thu_cong.csv")
d <- if (file.exists(f_xlsx)) readxl::read_excel(f_xlsx, col_types = "text") else
     if (file.exists(f_csv)) readr::read_csv(f_csv, col_types = readr::cols(.default = "c")) else
     stop("Không tìm thấy bảng của bước 1 trong ", THU_MUC_KHOA)

d <- d %>% mutate(khop = toupper(trimws(coalesce(khop, ""))),
                  loai = case_when(startsWith(muc_kiem_tra, "Creatinin") ~ "Creatinin",
                                   TRUE ~ muc_kiem_tra))
chua <- sum(!d$khop %in% c("C", "K"))
if (chua > 0) message("Còn ", chua, " dòng chưa điền C hoặc K; các dòng này không được tính.")

dd <- filter(d, khop %in% c("C", "K"))
theo_loai <- dd %>% group_by(loai) %>% summarise(so_muc = n(), khop = sum(khop == "C"), .groups = "drop")
nguoi_k <- dd %>% group_by(stt) %>% summarise(k = any(khop == "K"), .groups = "drop")

dong <- c("KẾT QUẢ ĐỐI CHIẾU THỦ CÔNG (chỉ có số đếm)",
          sprintf("Số người bệnh đã kiểm tra: %d", n_distinct(dd$stt)),
          sprintf("Số mục đã kiểm tra: %d; khớp: %d; không khớp: %d",
                  nrow(dd), sum(dd$khop == "C"), sum(dd$khop == "K")),
          sprintf("Số người có ít nhất một mục không khớp: %d", sum(nguoi_k$k)),
          sprintf("  %s: %d/%d mục khớp", theo_loai$loai, theo_loai$khop, theo_loai$so_muc),
          sprintf("Số dòng chưa điền: %d", chua))
writeLines(dong, "ket_qua_kiem_tra_thu_cong.txt", useBytes = FALSE)
cat(paste(dong, collapse = "\n"), "\n\nĐã ghi:", normalizePath("ket_qua_kiem_tra_thu_cong.txt"), "\n")
if (any(dd$khop == "K")) {
  cat("\nCác mục không khớp (chỉ hiện ở đây, không ghi vào tệp gửi đi):\n")
  print(as.data.frame(filter(dd, khop == "K") %>% select(stt, ma_nc, muc_kiem_tra, gia_tri_trong_du_lieu, ghi_chu)))
}
