# =====================================================================
#  chay_tat_ca.R --- Chạy toàn bộ nghiên cứu mô phỏng (phiên bản 2)
#  1. Mở file này trong RStudio, chọn Session > Set Working Directory >
#     To Source File Location.
#  2. Bấm Source. Các phần việc chạy song song trên nhiều lõi CPU; với 4 lõi
#     mất khoảng 2-3 giờ. Máy có thể chậm khi đang chạy; không cần mở gì thêm.
#  3. Nếu bị ngắt giữa chừng, chỉ cần bấm Source lại: phần nào đã có kết quả
#     trong ket_qua_v2/ sẽ được bỏ qua.
#  Không dùng dữ liệu bệnh nhân; chỉ dùng tham số tổng hợp.
#  Kết quả tổng hợp: ket_qua_v2/tong_hop.txt
# =====================================================================
THU_MUC <- "ket_qua_v2"
dir.create(THU_MUC, showWarnings = FALSE)
so_lan <- as.integer(Sys.getenv("SO_LAN", "500"))   # số lần lặp mỗi kịch bản (500 cho luận văn)

viec <- list()
hat <- c(S0 = 2026, S1 = 2027, S2 = 2028, S3 = 2029, S4 = 2030, S5 = 2031,
         S6 = 2032, S7 = 2033, S8 = 2034, S9 = 2035, S10 = 2036, S8b = 2037)
# xếp việc lâu trước (cỡ mẫu lớn, mô hình có tương quan chuỗi) để chia đều cho các lõi
for (k in c("S9", "S0", "S5", "S6", "S10", "S1", "S2", "S3", "S4", "S7", "S8", "S8b"))
  viec[[length(viec) + 1]] <- list(loai = "chinh", ten = k, seed = hat[[k]])
for (k in c("S0", "S9", "S10"))
  viec[[length(viec) + 1]] <- list(loai = "ktc", ten = k, seed = c(S0 = 2041, S9 = 2042, S10 = 2043)[[k]])
viec[[length(viec) + 1]] <- list(loai = "cox_ph", ten = "cox_ph", seed = 8)
viec[[length(viec) + 1]] <- list(loai = "cox_doc", ten = "cox_doc", seed = 11)

lam_viec <- function(v, thu_muc, so_lan) {
  f <- file.path(thu_muc, paste0(if (v$loai == "ktc") "ktc_" else "", v$ten, ".rds"))
  if (file.exists(f)) return(paste(v$ten, "đã có, bỏ qua"))
  t0 <- Sys.time()
  if (v$loai == "chinh") {
    source("mo_phong.R", local = TRUE, encoding = "UTF-8"); kq <- chay(v$ten, so_lan, v$seed)
  } else if (v$loai == "ktc") {
    source("mo_phong_mo_rong.R", local = TRUE, encoding = "UTF-8"); kq <- chay_ktc(v$ten, so_lan, v$seed)
  } else if (v$loai == "cox_doc") {
    source("mo_phong_mo_rong.R", local = TRUE, encoding = "UTF-8"); set.seed(v$seed); kq <- kiem_tra_cox()
  } else {
    source("mo_phong_bo_sung.R", local = TRUE, encoding = "UTF-8"); set.seed(v$seed)
    kq <- NULL
    for (sd1 in c(0, P_CO_SO$sd1)) for (fu in c(3, 10)) for (N in c(150, 1000, 5000))
      kq <- rbind(kq, kt_cox(N, fu, sd1, max(2, round((if (N == 5000) 200 else 500) * so_lan / 500))))
  }
  saveRDS(kq, f)
  paste(v$ten, "xong sau", round(difftime(Sys.time(), t0, units = "mins")), "phút")
}

so_loi <- max(1, min(length(viec), parallel::detectCores() - 1))
message("Chạy ", length(viec), " phần việc trên ", so_loi, " lõi, bắt đầu lúc ", format(Sys.time(), "%H:%M"))
if (so_loi > 1) {
  cl <- parallel::makeCluster(so_loi)
  parallel::clusterCall(cl, setwd, getwd())
  kq <- parallel::parLapplyLB(cl, viec, lam_viec, thu_muc = THU_MUC, so_lan = so_lan)
  parallel::stopCluster(cl)
} else kq <- lapply(viec, lam_viec, thu_muc = THU_MUC, so_lan = so_lan)
message(paste(unlist(kq), collapse = "\n"))

# kết quả kiểm tra công thức xác nhận nhầm và độ trễ không đổi so với phiên bản 1 (không phụ thuộc tham số M1)
if (!file.exists(file.path(THU_MUC, "xac_nhan.rds")) && file.exists("ket_qua/xac_nhan.rds"))
  file.copy("ket_qua/xac_nhan.rds", file.path(THU_MUC, "xac_nhan.rds"))
source("tong_hop.R", encoding = "UTF-8")
