# =====================================================================
#  tong_hop.R --- Tổng hợp kết quả mô phỏng (phiên bản 2) thành ket_qua_v2/tong_hop.txt
#  Chỉ có số tổng hợp.
# =====================================================================
if (!exists("THU_MUC")) THU_MUC <- "ket_qua_v2"
ten_kb <- c(S0 = "Cơ sở", S1 = "sigma = 4", S2 = "sigma = 10", S3 = "Khám 3 tháng/lần",
            S4 = "Khám 6 tháng/lần", S5 = "Tương quan psi = 0,25", S6 = "Tương quan psi = 0,5",
            S7 = "Lịch khám mang thông tin", S8 = "Quỹ đạo cong", S8b = "Quỹ đạo cong, sd2 = 1,0", S9 = "Huấn luyện N = 1000",
            S10 = "Huấn luyện trên nhóm đã chọn")
MOC <- c("0", "0.5", "1")
oe <- function(O, E) {  # tỷ số của hai trung bình và sai số Monte Carlo (phương pháp delta)
  ok <- !is.na(O) & !is.na(E); O <- O[ok]; E <- E[ok]; B <- length(O)
  if (!B) return(c(NA, NA)); r <- mean(O) / mean(E); c(r, sd(O - r * E) / mean(E) / sqrt(B))
}
mse <- function(x) { x <- x[!is.na(x)]; if (!length(x)) return(c(NA, NA)); c(mean(x), sd(x) / sqrt(length(x))) }
f2 <- function(v, d = 2) if (is.na(v[1])) "-" else sprintf(paste0("%.", d, "f (%.", d, "f)"), v[1], v[2])
q2 <- function(x) { x <- x[is.finite(x)]; if (!length(x)) "-" else paste(sprintf("%.2f", quantile(x, c(.025, .975))), collapse = "-") }
doc_kq <- function(k, tien_to = "") {
  f <- file.path(THU_MUC, paste0(tien_to, k, ".rds")); if (!file.exists(f)) return(NULL)
  x <- readRDS(f); h <- attr(x, "so_lan_hong"); x <- as.data.frame(x); attr(x, "so_lan_hong") <- h; x
}
cot <- function(r, ten) if (ten %in% names(r)) r[[ten]] else rep(NA_real_, nrow(r))

sink(file.path(THU_MUC, "tong_hop.txt"))
cat("MÔ PHỎNG PHIÊN BẢN 2 — mỗi ô: ước lượng (sai số Monte Carlo); [a-b]: phân vị 2,5-97,5% qua các lần lặp\n")
cat("Tham số cơ sở: M1 trên nhóm phân tích dọc; huấn luyện không chọn; tập kiểm tra = nhóm mới mắc;",
    "hết theo dõi ~ Đều(1, 3) năm; đánh giá từng mốc riêng\n")
cat(R.version.string, "; nlme", as.character(packageVersion("nlme")), "; survival", as.character(packageVersion("survival")),
    "; mvtnorm", tryCatch(as.character(packageVersion("mvtnorm")), error = function(e) "-"), "\n\n")

cat("=== Số lần lặp ===\n")
for (k in names(ten_kb)) { r <- doc_kq(k); if (is.null(r)) next
  h <- attr(r, "so_lan_hong")
  cat(sprintf("%-30s %s\n", ten_kb[k], paste(names(h), h, sep = "=", collapse = ", "))) }

cat("\n=== Bảng A. pi đối với T* (tập T* > s, không kiểm duyệt): O/E | AUC | độ dốc hiệu chuẩn; tham số ước lượng ===\n")
for (k in names(ten_kb)) { r <- doc_kq(k); if (is.null(r)) next
  cat(sprintf("--- %s: sigma_hat=%.2f b1_hat=%.2f | M2s khớp được=%s | psi_hat=%s nu_hat=%s | LRT<0,05=%s | biến cố A/B tập huấn luyện=%.1f/%.1f\n",
    ten_kb[k], mean(r$sig_hat), mean(r$b1_hat), sprintf("%.3f", mean(r$m2s_ok)),
    if (all(is.na(r$psi_hat))) "-" else sprintf("%.3f", median(r$psi_hat, na.rm = TRUE)),
    if (all(is.na(r$nu_hat))) "-" else sprintf("%.2f", median(r$nu_hat, na.rm = TRUE)),
    if (all(is.na(r$p_lrt))) "-" else sprintf("%.3f", mean(r$p_lrt < 0.05, na.rm = TRUE)),
    mean(r$nA_tr), mean(r$nB_tr)))
  for (s in MOC) cat(sprintf("   s=%-3s O/E pi=%s  O/E pi_s=%s  AUC=%s  slope=%.2f\n", s,
    f2(oe(cot(r, paste0("or_O_s", s)), cot(r, paste0("or_E_pi_s", s)))),
    f2(oe(cot(r, paste0("or_O_s", s)), cot(r, paste0("or_E_pi_s_s", s)))),
    f2(mse(cot(r, paste0("or_auc_pi_s", s))), 3), median(cot(r, paste0("or_slope_pi_s", s)), na.rm = TRUE)))
}

cat("\n=== Bảng B. Dự báo T_obs (quy tắc A) theo từng mốc, tập nguy cơ T_obs > s và còn theo dõi sau s ===\n")
cat("O/E_KM = (1 - S_KM(s+w|s)) / trung bình dự báo; O/E_cũ = cách đánh giá cũ trên người 'biết tình trạng';\n")
cat("AUC và Brier theo trọng số IPCW; IPA = 1 - Brier / Brier của mô hình không biến dự báo\n")
mm <- c(pi = "pi (mô hình tuyến tính)", pi_s = "pi (có tương quan chuỗi)", lmy = "LM Cox, giá trị gần nhất",
        lmb = "LM Cox, BLUP", cox = "Cox eGFR nền")
for (k in names(ten_kb)) { r <- doc_kq(k); if (is.null(r)) next
  cat(sprintf("\n--- %s\n", ten_kb[k]))
  for (s in MOC) {
    g <- function(x) cot(r, paste0(x, "_s", s))
    cat(sprintf("  s=%s: cỡ tập nguy cơ=%.0f, biết tình trạng=%.0f, nguy cơ KM=%.4f, không có lần đo trong cửa sổ=%.1f\n", s,
      mean(g("n_R")), mean(g("n_biet")), mean(g("nguy_co_km")), mean(g("n_khong_do"))))
    for (m in names(mm)) {
      E <- g(paste0("tt_E_", m)); if (all(is.na(E))) next
      O <- g(paste0("tt_O_km_", m))
      cat(sprintf("    %-26s O/E_KM=%s [%s]  O/E_cũ=%s [%s]  AUC=%s  Brier=%s  IPA=%.3f\n", mm[m],
        f2(oe(O, E)), q2(O / E), f2(oe(g(paste0("tt_O_cu_", m)), g(paste0("tt_E_cu_", m)))),
        q2(g(paste0("tt_O_cu_", m)) / g(paste0("tt_E_cu_", m))),
        f2(mse(g(paste0("tt_auc_", m))), 3), f2(mse(g(paste0("tt_brier_", m))), 4),
        1 - mean(g(paste0("tt_brier_", m)), na.rm = TRUE) / mean(g(paste0("tt_brier0_", m)), na.rm = TRUE)))
    }
    cat(sprintf("    %-26s O/E=%s [%s]  AUC=%s  AUC (chỉ người có lần đo trong cửa sổ)=%s  Brier=%s\n", "pi_obs",
      f2(oe(g("tt_O_pobs"), g("tt_E_pobs"))), q2(g("tt_O_pobs") / g("tt_E_pobs")),
      f2(mse(g("tt_auc_pobs")), 3), f2(mse(g("tt_auc_pobs_co_do")), 3), f2(mse(g("tt_brier_pobs")), 4)))
    cat(sprintf("    %-26s AUC=%s\n", "eGFR gần nhất", f2(mse(g("tt_auc_last")), 3)))
    cat(sprintf("    Tập đánh giá nhỏ (%s người), pi: O/E_KM [%s], O/E_cũ [%s]\n", "150",
      q2(g("oe_nho_pi")), q2(g("oe_cu_nho_pi"))))
  }
}

cat("\n=== Bảng C. Xác nhận nhầm, độ trễ, và so sánh với dữ liệu (tập kiểm tra, có kiểm duyệt) ===\n")
cat("Dữ liệu: tích lũy KM quy tắc A 1 năm 1,5%, 2 năm 5,5%; tỷ suất 3,33/100 năm-người; theo dõi trung vị 1,89 năm\n")
for (k in names(ten_kb)) { r <- doc_kq(k); if (is.null(r)) next
  cat(sprintf("%-30s nhầm A=%s B=%s | xác nhận được A=%.2f B=%.2f | trễ trung vị A=%.0f B=%.0f ngày | trước T* (A)=%.2f | KM 1 năm=%.3f 2 năm=%.3f | tỷ suất=%.2f | theo dõi trung vị=%.2f\n",
    ten_kb[k], f2(mse(r$nham_A), 4), f2(mse(r$nham_B), 4), mean(r$xn_A), mean(r$xn_B),
    365.25 * median(r$tre_A, na.rm = TRUE), 365.25 * median(r$tre_B, na.rm = TRUE), mean(r$som_A, na.rm = TRUE),
    mean(r$km1_A), mean(r$km2_A), mean(r$ty_suat_A), mean(r$tv_theo_doi)))
}

cat("\n=== Bảng G. Khoảng tin cậy cho pi (phương pháp delta): độ phủ theo khoảng của pi thật ===\n")
bang <- c("[1e-4, 0,01)", "[0,01, 0,1)", "[0,1, 1)")
for (k in c("S0", "S9", "S10")) { r <- doc_kq(k, "ktc_"); if (is.null(r)) next
  h <- attr(r, "so_lan_hong")
  cat(sprintf("--- %s: %s\n", ten_kb[k], paste(names(h), h, sep = "=", collapse = ", ")))
  for (s in MOC) {
    for (b in 1:3) { tg <- paste0("s", s, "_b", b)
      n <- sum(r[[paste0("n_", tg)]])
      cat(sprintf("   s=%-3s %-14s n=%6d  độ phủ=%.3f  độ rộng TB=%.4f  độ lệch TB=%.5f\n", s, bang[b], n,
        sum(r[[paste0("phu_", tg)]]) / n, sum(r[[paste0("rong_", tg)]]) / n, sum(r[[paste0("lech_", tg)]]) / n)) }
    cat(sprintf("   s=%-3s E: độ phủ=%.3f | se(E)/căn E (500 người)=%.2f | (150 người)=%.2f\n", s,
      mean(r[[paste0("phuE_s", s)]]), median(r[[paste0("seE_s", s)]] / sqrt(r[[paste0("Eh_s", s)]])),
      median(r[[paste0("seE_nho_s", s)]] / sqrt(r[[paste0("Eh_nho_s", s)]]))))
  }
}
f <- file.path(THU_MUC, "cox_ph.rds")
if (file.exists(f)) { cat("\n=== Bảng F. Giả định tỷ lệ nguy cơ ===\n"); print(readRDS(f), digits = 3) }
f <- file.path(THU_MUC, "cox_doc.rds")
if (file.exists(f)) { cat("\n=== Bảng H. Cox khi có độ dốc ngẫu nhiên: giới hạn, hàm nguy cơ, điểm cắt nhau ===\n"); print(readRDS(f), digits = 4) }
f <- file.path(THU_MUC, "xac_nhan.rds")
if (file.exists(f)) { x <- readRDS(f)
  cat("\n=== Bảng D. Công thức xác nhận nhầm (không đổi so với phiên bản 1) ===\n"); print(x$cong_thuc, digits = 3)
  cat("\n=== Bảng E. Độ trễ chẩn đoán (ngày) ===\n"); print(x$do_tre, digits = 3) }
sink()
cat(readLines(file.path(THU_MUC, "tong_hop.txt")), sep = "\n")
