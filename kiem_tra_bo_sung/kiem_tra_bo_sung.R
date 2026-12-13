# =============================================================================
#  kiem_tra_bo_sung.R --- Các kiểm tra bổ sung cho luận văn (mục 3.9)
#
#  1. Khớp lại M1, M2, M2s (REML, nlme) trên 182 người của nhóm phân tích dọc và trên
#     toàn bộ 203 người thỏa 5 tiêu chí (kể cả người chỉ có một lần đo) --- phân tích
#     độ nhạy 9; so sánh tham số và nguy cơ dự báo trung bình pi(s, 1) trên tập nguy cơ
#     của nhóm mới mắc tại s = 0; 0,5; 1.
#  2. Mẫu số nhỏ nhất của công thức nguy cơ (Định lý 2.2) trên các tập nguy cơ.
#  3. So sánh xấp xỉ x'V_beta x của Thuật toán 2.1 với công thức chính xác c'V_beta c
#     (Nhận xét 2.21), và xác suất trung bình đã mắc thật 1 - P(T* > s | Y).
#  4. Shapiro-Wilk trên BLUP chuẩn hóa của M2 (mỗi BLUP chia cho độ lệch chuẩn của nó).
#  5. Đếm mã ICD-10 E10-E14 trong nhóm mới mắc và nhóm phân tích dọc.
#
#  Cách khớp mô hình và cách tính pi giống hệt phan_tich.R (cùng công thức, cùng
#  điều khiển của nlme, cùng mvtnorm::TVPACK); khác ở chỗ khớp trên toàn bộ dữ liệu,
#  không qua kiểm định chéo.
#
#  Đầu vào: thư mục ket_qua/ do xu_ly_du_lieu_ckd/chay_pipeline.R tạo ra, gồm
#  benh_nhan.csv, chi_so_theo_ngay.csv và chan_doan.csv (dữ liệu đã mã hóa giả danh).
#  Chạy trong R:  THU_MUC_DU_LIEU <- "<thư mục ket_qua>"; source("kiem_tra_bo_sung.R", encoding = "UTF-8")
#  hoặc
#     Rscript kiem_tra_bo_sung.R ../xu_ly_du_lieu_ckd/ket_qua
#  Chỉ in số tổng hợp ra màn hình, không ghi dữ liệu người bệnh ra tệp.
# =============================================================================

# Thư mục dữ liệu: đặt biến THU_MUC_DU_LIEU trước khi source(), hoặc dùng mặc định dưới đây
if (!exists("THU_MUC_DU_LIEU")) THU_MUC_DU_LIEU <- "../xu_ly_du_lieu_ckd/ket_qua"
tham_so_dong_lenh <- commandArgs(trailingOnly = TRUE)
if (length(tham_so_dong_lenh)) THU_MUC_DU_LIEU <- tham_so_dong_lenh[1]

for (p in c("nlme", "mvtnorm")) if (!requireNamespace(p, quietly = TRUE)) stop("Cần cài gói ", p)
set.seed(2026)                    # chỉ dùng nếu TVPACK lỗi và phải chuyển sang GenzBretz
C0 <- 60; w <- 1; MOC_S <- c(0, 0.5, 1)
la_dung <- function(x) x %in% c(TRUE, "TRUE", "True", "true")
doc <- function(f) read.csv(file.path(THU_MUC_DU_LIEU, f), encoding = "UTF-8", stringsAsFactors = FALSE)

# ---- dữ liệu (như phan_tich.R, hàm lam_chuoi) --------------------------------
bn <- doc("benh_nhan.csv"); cs <- doc("chi_so_theo_ngay.csv")
bn$ngay_t0 <- as.Date(bn$ngay_t0)
bn$nu <- as.integer(bn$gioi %in% "nu")
bn$tuoi_c <- (bn$tuoi_t0 - 65) / 10
cs <- cs[la_dung(cs$dung_cho_bien_co) & !is.na(cs$egfr) & !is.na(cs$t_nam) & cs$t_nam >= -1e-9, ]
cs$t <- pmax(cs$t_nam, 0)
dl <- aggregate(egfr ~ ma_nc + t, data = cs, FUN = mean)
dl <- merge(dl, bn[, c("ma_nc", "tuoi_c", "nu")], by = "ma_nc")
dl <- dl[order(dl$ma_nc, dl$t), ]

ids_doc <- bn$ma_nc[la_dung(bn$nhom_phan_tich_doc)]
ids_203 <- bn$ma_nc[la_dung(bn$b5_chua_krt)]
ids_mm  <- bn$ma_nc[la_dung(bn$nhom_tien_luong_moi_mac)]
d182 <- dl[dl$ma_nc %in% ids_doc, ]
d203 <- dl[dl$ma_nc %in% ids_203, ]
so_do_203 <- table(d203$ma_nc)
cat(sprintf("182: %d người, %d lần đo | 203: %d người, %d lần đo, %d người chỉ có 1 lần đo\n",
            length(unique(d182$ma_nc)), nrow(d182), length(so_do_203), nrow(d203), sum(so_do_203 == 1)))

t_cuoi <- tapply(dl$t, dl$ma_nc, max)
bn$tA <- as.numeric(as.Date(bn$egfr_xac_nhan_A) - bn$ngay_t0) / 365.25
bn$t_cuoi <- as.numeric(t_cuoi[bn$ma_nc])

# ---- khớp mô hình (như phan_tich.R, hàm khop_lmm) ----------------------------
dk <- nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200, niterEM = 50, returnObject = TRUE)
khop_lmm <- function(d, ct, chuoi = FALSE) {
  thu <- function(rnd, cor) tryCatch(suppressWarnings(
    nlme::lme(fixed = ct, random = rnd, correlation = cor, data = d, method = "REML", control = dk,
              na.action = na.omit)), error = function(e) NULL)
  if (chuoi) {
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

tham_so_tq <- function(f) {
  cs_ <- f$modelStruct$corStruct
  if (is.null(cs_)) return(c(range = NA_real_, nugget = NA_real_))
  v <- coef(cs_, unconstrained = FALSE)
  c(range = unname(v["range"]), nugget = if ("nugget" %in% names(v)) unname(v["nugget"]) else 0)
}
F <- list()
for (tag in c("182", "203")) {
  d <- if (tag == "182") d182 else d203
  F[[paste0("M1_", tag)]]  <- khop_lmm(d, CT1)
  F[[paste0("M2_", tag)]]  <- khop_lmm(d, CT2)
  F[[paste0("M2s_", tag)]] <- khop_lmm(d, CT2, chuoi = TRUE)
}
for (k in names(F)) {
  f <- F[[k]]; D <- as.matrix(nlme::getVarCov(f)); tq <- tham_so_tq(f)
  cat(sprintf("%-8s beta = %s | sd0 = %.2f sd1 = %.2f rho = %.2f sigma = %.2f%s AIC = %.1f\n", k,
              paste(sprintf("%.2f", nlme::fixef(f)), collapse = " "), sqrt(D[1, 1]), sqrt(D[2, 2]),
              D[1, 2] / sqrt(D[1, 1] * D[2, 2]), f$sigma,
              if (is.na(tq["range"])) "" else sprintf(" nu = %.3f psi = %.3f", tq["nugget"], tq["range"]), AIC(f)))
}
for (tag in c("182", "203"))
  cat(sprintf("AIC(M2) - AIC(M2s), %s: %.1f\n", tag, AIC(F[[paste0("M2_", tag)]]) - AIC(F[[paste0("M2s_", tag)]])))
se <- sqrt(diag(as.matrix(vcov(F$M2_182))))
cat("M2: (203 - 182)/SE =", sprintf("%.2f", (nlme::fixef(F$M2_203) - nlme::fixef(F$M2_182)) / se), "\n")

# ---- nguy cơ pi(s, w) (như phan_tich.R; thêm tùy chọn công thức chính xác) -----
tham_so_mh <- function(f) list(b = nlme::fixef(f), D = as.matrix(nlme::getVarCov(f)), s2 = f$sigma^2,
                               Vbeta = as.matrix(vcov(f)), tq = tham_so_tq(f))
ma_tran_R <- function(t1, t2, tq) {
  d <- abs(outer(t1, t2, "-"))
  if (is.na(tq["range"])) return((d < 1e-9) * 1)
  R <- (1 - tq["nugget"]) * exp(-d / tq["range"]); R[d < 1e-9] <- 1; R
}
thiet_ke <- function(tt, x0) {
  nd <- data.frame(t = tt, tuoi_c = x0$tuoi_c, nu = x0$nu, egfr = 0)
  list(X = model.matrix(RHS2, nd), Z = cbind(1, tt))
}
hau_nghiem <- function(mt, x0, t_p, y_p) {
  tk <- thiet_ke(t_p, x0); q <- ncol(mt$D)
  stopifnot(identical(colnames(tk$X), names(mt$b)))
  Zp <- tk$Z[, seq_len(q), drop = FALSE]
  Spp <- Zp %*% mt$D %*% t(Zp) + mt$s2 * ma_tran_R(t_p, t_p, mt$tq)
  Si <- solve(Spp); r <- y_p - drop(tk$X %*% mt$b)
  list(mt = mt, x0 = x0, q = q, Xp = tk$X, Zp = Zp, Si = Si,
       bh = drop(mt$D %*% t(Zp) %*% Si %*% r), Vb = mt$D - mt$D %*% t(Zp) %*% Si %*% Zp %*% mt$D)
}
# chinh_xac = TRUE: thay x(u) bằng c(u) = x(u) - X' Sigma^-1 Z D z(u) (Henderson 1975; Kackar & Harville 1984)
m_that <- function(ps, tt, chinh_xac = FALSE) {
  tk <- thiet_ke(tt, ps$x0); Z <- tk$Z[, seq_len(ps$q), drop = FALSE]; X <- tk$X
  mu <- drop(X %*% ps$mt$b + Z %*% ps$bh)
  if (chinh_xac) X <- X - Z %*% ps$mt$D %*% t(ps$Zp) %*% ps$Si %*% ps$Xp
  list(mu = mu, S = Z %*% ps$Vb %*% t(Z) + X %*% ps$mt$Vbeta %*% t(X))
}
p2_tren <- function(mu, S) {
  S <- (S + t(S)) / 2 + diag(1e-10, 2)
  p <- tryCatch(mvtnorm::pmvnorm(upper = c(-C0, -C0), mean = -mu, sigma = S,
                                 algorithm = mvtnorm::TVPACK(abseps = 1e-6))[1],
                error = function(e) mvtnorm::pmvnorm(lower = c(C0, C0), upper = c(Inf, Inf), mean = mu, sigma = S,
                                                     algorithm = mvtnorm::GenzBretz(abseps = 1e-6))[1])
  min(max(p, 0), 1)
}
p2_tren_duoi <- function(mu, S) {
  S <- (S + t(S)) / 2 + diag(1e-10, 2); S2 <- S; S2[1, 2] <- S2[2, 1] <- -S[1, 2]
  p <- tryCatch(mvtnorm::pmvnorm(upper = c(-C0, C0), mean = c(-mu[1], mu[2]), sigma = S2,
                                 algorithm = mvtnorm::TVPACK(abseps = 1e-6))[1],
                error = function(e) mvtnorm::pmvnorm(lower = c(C0, -Inf), upper = c(Inf, C0), mean = mu, sigma = S,
                                                     algorithm = mvtnorm::GenzBretz(abseps = 1e-6))[1])
  min(max(p, 0), 1)
}
# trả về tử số và mẫu số của pi_i(s, w) [Định lý 2.2]
pi_tu_mau <- function(ps, s, chinh_xac = FALSE) {
  if (s <= 1e-9) {
    m <- m_that(ps, c(0, w), chinh_xac)
    c(tu = p2_tren_duoi(m$mu, m$S), mau = pnorm((m$mu[1] - C0) / sqrt(m$S[1, 1])))
  } else {
    m <- m_that(ps, c(0, s, s + w), chinh_xac)
    c(tu = p2_tren_duoi(m$mu[c(2, 3)], m$S[c(2, 3), c(2, 3)]), mau = p2_tren(m$mu[c(1, 2)], m$S[c(1, 2), c(1, 2)]))
  }
}
tap_nguy_co <- function(s) {
  b <- bn[bn$ma_nc %in% ids_mm, ]
  b$ma_nc[(is.na(b$tA) | b$tA > s + 1e-9) & b$t_cuoi > s + 1e-9]
}
tinh <- function(key, s, chinh_xac = FALSE) {
  mt <- tham_so_mh(F[[key]])
  t(vapply(tap_nguy_co(s), function(id) {
    di <- dl[dl$ma_nc == id, ]; cu <- di[di$t <= s + 1e-9, ]
    pi_tu_mau(hau_nghiem(mt, di[1, c("tuoi_c", "nu")], cu$t, cu$egfr), s, chinh_xac)
  }, c(tu = 0, mau = 0)))
}

cat("\ns    mô hình   tập nguy cơ  pi trung bình (%)  mẫu số nhỏ nhất  số mẫu số < 1e-12\n")
for (s in MOC_S) for (key in c("M2_182", "M2_203", "M2s_182", "M2s_203")) {
  a <- tinh(key, s); ok <- a[, "mau"] >= 1e-12
  cat(sprintf("%-4s %-8s %8d %14.2f %16.3f %12d\n", s, key, nrow(a),
              100 * mean(a[ok, "tu"] / a[ok, "mau"]), min(a[, "mau"]), sum(!ok)))
}

cat("\ns    mô hình   pi TB xấp xỉ (%)  pi TB chính xác (%)  thay đổi tương đối (%)  lệch lớn nhất (điểm %)  TB đã mắc thật (%)\n")
for (s in MOC_S) for (key in c("M2_182", "M2s_182")) {
  a <- tinh(key, s); e <- tinh(key, s, chinh_xac = TRUE)
  pa <- a[, "tu"] / a[, "mau"]; pe <- e[, "tu"] / e[, "mau"]
  cat(sprintf("%-4s %-8s %12.2f %18.2f %20.1f %22.2f %18.1f\n", s, key, 100 * mean(pa), 100 * mean(pe),
              100 * (mean(pe) / mean(pa) - 1), 100 * max(abs(pe - pa)), 100 * mean(1 - a[, "mau"])))
}

# ---- BLUP chuẩn hóa của M2 trên 182 người ---------------------------------------
mt <- tham_so_mh(F$M2_182); goc <- c(); chuan <- c()
for (id in unique(d182$ma_nc)) {
  di <- d182[d182$ma_nc == id, ]
  ps <- hau_nghiem(mt, di[1, c("tuoi_c", "nu")], di$t, di$egfr)
  goc <- rbind(goc, ps$bh); chuan <- rbind(chuan, ps$bh / sqrt(diag(mt$D - ps$Vb)))
}
bat_doi_xung <- function(x) { x <- x - mean(x); mean(x^3) / mean(x^2)^1.5 }
cat("\n")
for (j in 1:2) cat(sprintf("BLUP %s: Shapiro-Wilk gốc p = %.1e; chuẩn hóa p = %.1e, hệ số bất đối xứng = %.2f\n",
                           c("hệ số chặn", "độ dốc")[j], shapiro.test(goc[, j])$p.value,
                           shapiro.test(chuan[, j])$p.value, bat_doi_xung(chuan[, j])))

# ---- mã ICD-10 đái tháo đường ---------------------------------------------------
cd <- tryCatch(doc("chan_doan.csv"), error = function(e) NULL)
if (is.null(cd)) {
  cat("\nKhông có chan_doan.csv: bỏ qua phần đếm mã ICD-10.\n")
} else {
  u <- toupper(as.character(cd$icd))
  cd$nhom <- ifelse(grepl("^E1[0-4]", u), substr(u, 1, 3), NA)
  cat("\n")
  for (nh in list(list("nhóm mới mắc", ids_mm), list("nhóm phân tích dọc", ids_doc))) {
    x <- cd[cd$ma_nc %in% nh[[2]] & !is.na(cd$nhom), ]
    ma <- split(x$nhom, x$ma_nc)
    cat(sprintf("%s: %d người; có E11: %d; có E10: %d; chỉ E10: %d; không có mã E10-E14: %d\n", nh[[1]],
                length(nh[[2]]), sum(vapply(ma, function(v) "E11" %in% v, TRUE)),
                sum(vapply(ma, function(v) "E10" %in% v, TRUE)),
                sum(vapply(ma, function(v) all(v == "E10"), TRUE)), length(nh[[2]]) - length(ma)))
  }
}
cat("\n", R.version.string, "; nlme ", as.character(packageVersion("nlme")),
    "; mvtnorm ", as.character(packageVersion("mvtnorm")), "\n", sep = "")
