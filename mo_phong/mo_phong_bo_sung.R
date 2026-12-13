# =====================================================================
#  mo_phong_bo_sung.R --- Hai phần mô phỏng không cần khớp mô hình:
#   (1) kiểm tra công thức xác nhận nhầm và độ trễ (Định lý 2.3);
#   (2) giả định tỷ lệ nguy cơ của Cox khi biến cố định nghĩa bởi ngưỡng (Mệnh đề 2.7).
#  Chạy: Rscript mo_phong_bo_sung.R   ->  ket_qua/xac_nhan.rds, ket_qua/cox_ph.rds
# =====================================================================
source("mo_phong.R", encoding = "UTF-8")
suppressMessages(library(survival))
dir.create("ket_qua", showWarnings = FALSE)

# Quy tắc xác nhận, vector hóa (cho dữ liệu đã sắp theo id, t)
xac_nhan_nhanh <- function(d, c, ell) {
  ab <- d$y < c; id <- d$id; t <- d$t; n <- length(t)
  ids <- unique(id)
  # quy tắc B: lần bất thường sớm nhất cách lần bất thường đầu tiên >= ell
  f <- rep(Inf, n); fa <- tapply(t[ab], id[ab], min)
  f[ab] <- fa[as.character(id[ab])]
  f_all <- fa[as.character(id)]; f_all[is.na(f_all)] <- Inf
  cB <- ab & (t - f_all >= ell - 1e-9)
  TB <- tapply(ifelse(cB, t, Inf), id, min)
  # quy tắc A: chuỗi bất thường liên tiếp kéo dài >= ell
  prev_ab <- c(FALSE, ab[-n]); prev_id <- c(-1, id[-n])
  newrun <- ab & (!prev_ab | id != prev_id)
  runid <- cumsum(newrun)
  rs <- rep(NA_real_, n); st <- tapply(t[ab], runid[ab], min)
  rs[ab] <- st[as.character(runid[ab])]
  cA <- ab & (t - rs >= ell - 1e-9)
  TA <- tapply(ifelse(cA, t, Inf), id, min)
  data.frame(id = as.integer(names(TA)), TA = as.vector(TA), TB = as.vector(TB[names(TA)]),
             tlast = as.vector(tapply(t, id, max)[names(TA)]))
}

# ---------------------------------------------------------------------
# (1a) Công thức xác nhận nhầm: eGFR thật ổn định ở c + d, K lần đo cách nhau >= ell
# ---------------------------------------------------------------------
kt_cong_thuc <- function(nsim = 2e5, sig = 7.3) {
  out <- NULL
  for (d in c(2, 5, 10, 15)) for (K in c(2, 3, 5, 8)) {
    p <- pnorm(-d / sig)
    B <- matrix(rnorm(nsim * K, 0, sig) < -d, nsim)
    # B: ít nhất hai lần bất thường; A: có hai lần bất thường liên tiếp
    emB <- mean(rowSums(B) >= 2)
    emA <- mean(if (K >= 2) rowSums(B[, -1, drop = FALSE] & B[, -K, drop = FALSE]) > 0 else FALSE)
    a <- c(1, 1); for (k in 2:K) a[k + 1] <- (1 - p) * a[k] + p * (1 - p) * a[k - 1]
    out <- rbind(out, data.frame(d = d, K = K, rho = 0, p = p,
      ctA = 1 - a[K + 1], mpA = emA, ctB = 1 - (1 - p)^K - K * p * (1 - p)^(K - 1), mpB = emB))
  }
  for (d in c(2, 5, 10)) for (rho in c(0.3, 0.6)) {
    z1 <- rnorm(nsim); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(nsim)
    em <- mean(sig * z1 < -d & sig * z2 < -d)
    ct <- pbinorm(-d / sig, -d / sig, rho)
    out <- rbind(out, data.frame(d = d, K = 2, rho = rho, p = pnorm(-d / sig),
                                 ctA = ct, mpA = em, ctB = ct, mpB = em))
  }
  out
}

# ---------------------------------------------------------------------
# (1b) Độ trễ chẩn đoán: quỹ đạo giảm, lịch khám đều hoặc không đều, có hoặc không có nhiễu
# ---------------------------------------------------------------------
kt_do_tre <- function(n = 20000, sig = 0, Dd = 140, deu = TRUE, ell = 90 / 365.25, c = 60) {
  Dl <- Dd / 365.25
  # người có eGFR thật giảm tuyến tính, cắt ngưỡng tại T* trong (1, 6) năm
  Ts <- runif(n, 1, 6); b1 <- -runif(n, 1, 6); b0 <- c - b1 * Ts
  t1 <- -runif(n, 0, Dl)                       # pha ngẫu nhiên của lịch khám
  res <- matrix(NA, n, 2)
  for (i in seq_len(n)) {
    g <- if (deu) rep(Dl, 200) else rgamma(200, shape = 1 / 0.4^2, scale = Dl * 0.4^2)
    tt <- t1[i] + c(0, cumsum(g)); tt <- tt[tt <= Ts[i] + 4]
    y <- b0[i] + b1[i] * tt + rnorm(length(tt), 0, sig)
    res[i, ] <- xac_nhan_1(tt, y, c, ell) - Ts[i]
  }
  L <- ceiling(ell / Dl - 1e-9) * Dl
  fA <- is.finite(res[, 1]); fB <- is.finite(res[, 2])
  data.frame(sig = sig, Dd = Dd, deu = deu, L_ngay = L * 365.25,
             xn_A = mean(fA), xn_B = mean(fB),
             tb_A = mean(res[fA, 1]) * 365.25, tv_A = median(res[fA, 1]) * 365.25,
             tb_B = mean(res[fB, 2]) * 365.25, tv_B = median(res[fB, 2]) * 365.25,
             trong_khoang = mean(res[fA, 1] > L - 1e-9 & res[fA, 1] <= L + Dl + 1e-9),
             truoc_Tstar_A = mean(res[fA, 1] < 0), truoc_Tstar_B = mean(res[fB, 2] < 0),
             ly_thuyet_tb = (L + Dl / 2) * 365.25)
}


# Tỷ số log-HR giai đoạn sau / giai đoạn trước, cắt tại trung vị thời điểm biến cố
hai_giai_doan <- function(tt, ev, x) {
  cut <- median(tt[ev == 1])
  dd <- survSplit(Surv(tt, ev) ~ x, data = data.frame(tt = tt, ev = ev, x = x),
                  cut = cut, episode = "gd")
  dd$sau <- as.integer(dd$gd == 2)
  f <- coxph(Surv(tstart, tt, ev) ~ x + x:sau, data = dd)
  b <- coef(f); unname((b[1] + b[2]) / b[1])
}

# ---------------------------------------------------------------------
# (2) Giả định tỷ lệ nguy cơ: Cox(T* ~ eGFR nền đo được) và Cox(T_obs ~ eGFR nền)
# ---------------------------------------------------------------------
kt_cox <- function(N, fu, sd1, B) {
  P <- modifyList(P_CO_SO, list(sd1 = sd1, fu = fu, kd = NULL))   # kd = NULL: không kiểm duyệt, theo dõi đủ fu năm
  out <- matrix(NA, B, 8)
  for (b in seq_len(B)) {
    g <- sinh_nhom(N, P, fu)
    y0 <- g$d$y[!duplicated(g$d$id)]; ids <- g$d$id[!duplicated(g$d$id)]
    Ts <- g$nd$Tstar[match(ids, g$nd$id)]
    keep <- Ts > 0
    tt <- pmin(Ts, fu)[keep]; ev <- as.integer(Ts <= fu)[keep]; x <- y0[keep]
    r1 <- tryCatch({
      f <- coxph(Surv(tt, ev) ~ x)
      z <- cox.zph(f)
      c(z$table[1, "p"], coef(f)[1], hai_giai_doan(tt, ev, x), sum(ev))
    }, error = function(e) rep(NA, 4))
    xn <- xac_nhan_nhanh(g$d, P$c, P$ell)
    tA <- pmin(xn$TA, xn$tlast); eA <- as.integer(xn$TA <= xn$tlast)
    xA <- y0[match(xn$id, ids)]
    r2 <- tryCatch({
      f <- coxph(Surv(tA, eA) ~ xA)
      z <- cox.zph(f)
      c(z$table[1, "p"], coef(f)[1], hai_giai_doan(tA, eA, xA), sum(eA))
    }, error = function(e) rep(NA, 4))
    out[b, ] <- c(r1, r2)
  }
  colnames(out) <- c("p_T", "b_T", "rat_T", "ev_T", "p_A", "b_A", "rat_A", "ev_A")
  data.frame(N = N, fu = fu, sd1 = sd1, B = B, B_ok = sum(!is.na(out[, "p_T"])),
             tu_choi_T = mean(out[, "p_T"] < 0.05, na.rm = TRUE), ev_T = mean(out[, "ev_T"], na.rm = TRUE),
             rat_T = median(out[, "rat_T"], na.rm = TRUE), hr10_T = exp(10 * mean(out[, "b_T"], na.rm = TRUE)),
             tu_choi_A = mean(out[, "p_A"] < 0.05, na.rm = TRUE), ev_A = mean(out[, "ev_A"], na.rm = TRUE),
             rat_A = median(out[, "rat_A"], na.rm = TRUE), hr10_A = exp(10 * mean(out[, "b_A"], na.rm = TRUE)))
}

if (sys.nframe() == 0) {
  a <- commandArgs(TRUE); phan <- if (length(a)) a[1] else "tat_ca"
  if (phan %in% c("tat_ca", "xac_nhan")) {
    set.seed(7)
    ct <- kt_cong_thuc()
    dt <- rbind(kt_do_tre(sig = 0, Dd = 90), kt_do_tre(sig = 0, Dd = 140), kt_do_tre(sig = 0, Dd = 182),
                kt_do_tre(sig = 0, Dd = 140, deu = FALSE),
                kt_do_tre(sig = 7.3, Dd = 140), kt_do_tre(sig = 7.3, Dd = 140, deu = FALSE))
    saveRDS(list(cong_thuc = ct, do_tre = dt), "ket_qua/xac_nhan.rds")
    print(ct); print(dt)
  }
  if (phan %in% c("tat_ca", "cox")) {
    set.seed(8)
    cx <- NULL
    for (sd1 in c(0, P_CO_SO$sd1)) for (fu in c(3, 10)) for (N in c(150, 1000, 5000)) {
      B <- if (N == 5000) 200 else 500
      cx <- rbind(cx, kt_cox(N, fu, sd1, B)); print(tail(cx, 1))
      saveRDS(cx, "ket_qua/cox_ph.rds")
    }
  }
}
