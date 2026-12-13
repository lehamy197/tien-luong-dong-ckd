# =====================================================================
#  mo_phong.R --- Nghiên cứu mô phỏng cho luận văn (phiên bản 2, tháng 12/2026)
#  Không dùng dữ liệu bệnh nhân: chỉ dùng các tham số tổng hợp đã ước lượng.
#  Chạy:  Rscript mo_phong.R <kịch_bản> <số_lần_lặp> <hạt_giống>
#         ví dụ: Rscript mo_phong.R S0 500 2026
#  Kết quả: ket_qua/<kịch_bản>.rds (mỗi dòng là một lần lặp).
#
#  Thay đổi so với phiên bản 1 (theo nhận xét của người hướng dẫn):
#   - tham số lấy từ M1 khớp trên nhóm phân tích dọc (không chọn theo eGFR nền),
#     nên cơ chế sinh dữ liệu không còn bị chọn mẫu hai lần;
#   - tập huấn luyện không chọn theo eGFR nền (giống phân tích dữ liệu mới);
#     kịch bản S10 là cách làm cũ: huấn luyện trên nhóm đã chọn;
#   - có kiểm duyệt: mỗi người hết theo dõi tại một thời điểm ngẫu nhiên;
#   - đánh giá từng mốc riêng (không gộp), tỷ lệ biến cố quan sát ước lượng bằng
#     Kaplan-Meier trong tập nguy cơ, điểm Brier và AUC tính theo trọng số IPCW;
#     cách đánh giá cũ ("biết tình trạng") vẫn được tính để thấy độ chệch của nó.
# =====================================================================
suppressMessages({ library(nlme); library(survival) })

# ---------------------------------------------------------------------
# 1. Tham số cơ sở: M1 khớp trên nhóm phân tích dọc (182 người, 1.016 lần đo)
# ---------------------------------------------------------------------
P_CO_SO <- list(
  b0 = 78.73, b1 = -1.27, sd0 = 17.17, sd1 = 2.80, rho01 = 0.116,  # quỹ đạo thật
  sig = 7.23,           # độ lệch chuẩn dao động trong người (tổng)
  psi = NA, nu = 1,     # tương quan chuỗi: rho(D) = (1 - nu) exp(-D/psi); nu = 1: độc lập
  gap = 4.6 / 12,       # khoảng cách khám trung bình (năm)
  cvgap = 0.4,          # hệ số biến thiên của khoảng cách khám
  thong_tin = FALSE,    # TRUE: hẹn sớm gấp đôi khi lần đo gần nhất < 65
  sd2 = 0,              # độ lệch chuẩn hệ số bậc hai ngẫu nhiên (0: tuyến tính)
  N = 180, Ntest = 1000, fu = 3,
  kd = c(1, 3),         # kiểm duyệt: hết theo dõi tại thời điểm ~ Đều(1, 3) năm; NULL: theo dõi đủ fu năm
  n_nho = 150,          # cỡ tập đánh giá nhỏ, gần với cỡ tập nguy cơ của dữ liệu
  c = 60, ell = 90 / 365.25, s = c(0, 0.5, 1), w = 1,
  R = 300,              # số lần rút cho pi_obs
  M2s = FALSE,          # có khớp mô hình có tương quan chuỗi hay không
  chon = 60,            # tập kiểm tra = nhóm mới mắc: giá trị đo tại t0 >= chon
  chon_tr = -Inf        # tập huấn luyện: không chọn theo eGFR nền (-Inf)
)

KICH_BAN <- list(
  S0 = list(),                                   # cơ sở
  S1 = list(sig = 4),  S2 = list(sig = 10),       # sai số đo
  S3 = list(gap = 3 / 12), S4 = list(gap = 6 / 12),  # khoảng cách khám
  S5 = list(psi = 0.25, nu = 0.3), S6 = list(psi = 0.5, nu = 0.3),  # tương quan chuỗi
  S7 = list(thong_tin = TRUE),                   # lịch khám mang thông tin (vi phạm G2, giữ G2')
  S8 = list(sd2 = 0.7),                          # quỹ đạo cong (vi phạm G3)
  S8b = list(sd2 = 1.0),                         # quỹ đạo cong ở mức ước lượng từ dữ liệu (độ lệch chuẩn hệ số t^2 = 1,00)
  S9 = list(N = 1000),                           # cỡ mẫu huấn luyện lớn
  S10 = list(chon_tr = 60, N = 150)              # cách làm cũ: huấn luyện trên nhóm đã chọn (eGFR nền >= 60)
)
KICH_BAN$S0$M2s <- TRUE; KICH_BAN$S5$M2s <- TRUE; KICH_BAN$S6$M2s <- TRUE

# ---------------------------------------------------------------------
# 2. Phân phối chuẩn hai chiều, vector hóa: công thức tích phân của Sheppard (1898),
#    Phi2(h, k; r) = Phi(h) Phi(k) + (1 / 2pi) int_0^{arcsin r} exp(-(h^2 + k^2 - 2hk sin t) / (2 cos^2 t)) dt,
#    tính bằng cầu phương Gauss-Legendre 48 nút theo t.
# ---------------------------------------------------------------------
gl_nut <- function(n) {  # nút và trọng số Gauss-Legendre trên [-1, 1] (Golub-Welsch)
  i <- seq_len(n - 1); b <- i / sqrt(4 * i^2 - 1)
  J <- matrix(0, n, n); J[cbind(i, i + 1)] <- b; J[cbind(i + 1, i)] <- b
  e <- eigen(J, symmetric = TRUE)
  list(x = e$values, w = 2 * e$vectors[1, ]^2)
}
GL <- gl_nut(48)
# Phi2(h, k; r) = P(X <= h, Y <= k), X, Y chuẩn tắc tương quan r
pbinorm <- function(h, k, r) {
  n <- length(h); r <- rep_len(r, n)
  a <- asin(pmin(pmax(r, -0.999999), 0.999999))
  th <- outer(a, (GL$x + 1) / 2)                 # n x m
  num <- outer(h^2 + k^2, rep(1, length(GL$x))) - 2 * (h * k) * sin(th)
  f <- exp(-num / (2 * cos(th)^2))
  pnorm(h) * pnorm(k) + (a / 2) * as.vector(f %*% GL$w) / (2 * pi)
}

# ---------------------------------------------------------------------
# 3. Sinh dữ liệu
# ---------------------------------------------------------------------
sinh_nguoi <- function(n, P) {
  # hệ số ngẫu nhiên (chặn, dốc, bậc hai)
  z1 <- rnorm(n); z2 <- rnorm(n)
  b0 <- P$b0 + P$sd0 * z1
  b1 <- P$b1 + P$sd1 * (P$rho01 * z1 + sqrt(1 - P$rho01^2) * z2)
  b2 <- if (P$sd2 > 0) rnorm(n, 0, P$sd2) else rep(0, n)
  data.frame(id = seq_len(n), b0 = b0, b1 = b1, b2 = b2)
}

m_that <- function(nd, t) nd$b0 + nd$b1 * t + nd$b2 * t^2

T_that <- function(nd, c) {   # thời điểm mắc thật T* (Inf nếu không bao giờ)
  A <- nd$b0 - c; B <- nd$b1; C <- nd$b2
  out <- rep(Inf, nrow(nd))
  out[A < 0] <- 0
  lin <- A >= 0 & C == 0
  out[lin & B < 0] <- (A / -B)[lin & B < 0]
  qd <- A >= 0 & C != 0
  if (any(qd)) {
    disc <- B[qd]^2 - 4 * A[qd] * C[qd]
    r1 <- (-B[qd] - sqrt(pmax(disc, 0))) / (2 * C[qd])
    r2 <- (-B[qd] + sqrt(pmax(disc, 0))) / (2 * C[qd])
    r1[r1 < 0 | disc < 0] <- Inf; r2[r2 < 0 | disc < 0] <- Inf
    out[qd] <- pmin(r1, r2)
  }
  out
}

# Sinh lịch khám và giá trị đo cho nhóm người; trả về dữ liệu dạng dài.
# Mỗi người hết theo dõi tại thời điểm fu_i: = fu nếu không có kiểm duyệt (P$kd = NULL),
# ngược lại fu_i = min(Đều(kd[1], kd[2]), fu).
sinh_do <- function(nd, P, fu = P$fu) {
  n <- nrow(nd)
  sW <- if (is.na(P$psi)) 0 else P$sig * sqrt(1 - P$nu)
  sE <- if (is.na(P$psi)) P$sig else P$sig * sqrt(P$nu)
  fui <- if (is.null(P$kd)) rep(fu, n) else pmin(runif(n, P$kd[1], P$kd[2]), fu)
  t <- rep(0, n); W <- rnorm(n, 0, sW); alive <- rep(TRUE, n)
  out <- vector("list", 200); k <- 0
  repeat {
    idx <- which(alive)
    if (!length(idx)) break
    y <- m_that(nd[idx, ], t[idx]) + W[idx] + rnorm(length(idx), 0, sE)
    k <- k + 1; out[[k]] <- data.frame(id = nd$id[idx], t = t[idx], y = y)
    mg <- rep(P$gap, length(idx))
    if (P$thong_tin) mg[y < 65] <- P$gap / 2
    sh <- 1 / P$cvgap^2
    g <- rgamma(length(idx), shape = sh, scale = mg / sh)
    g <- pmax(g, 7 / 365.25)
    tn <- t[idx] + g
    if (sW > 0) {
      e <- exp(-g / P$psi)
      W[idx] <- W[idx] * e + sW * sqrt(1 - e^2) * rnorm(length(idx))
    }
    t[idx] <- tn
    alive[idx[tn > fui[idx]]] <- FALSE
  }
  d <- do.call(rbind, out[seq_len(k)])
  d[order(d$id, d$t), ]
}

# Nhóm mới mắc: giữ người có giá trị đo tại t0 >= c
sinh_nhom <- function(n, P, fu = P$fu) {
  nd_all <- NULL; d_all <- NULL; got <- 0; off <- 0
  while (got < n) {
    m <- ceiling((n - got) * 1.25) + 20
    nd <- sinh_nguoi(m, P); nd$id <- nd$id + off; off <- off + m
    d <- sinh_do(nd, P, fu)
    y0 <- d$y[!duplicated(d$id)]; id0 <- d$id[!duplicated(d$id)]
    keep <- id0[y0 >= P$chon]
    keep <- keep[seq_len(min(length(keep), n - got))]
    nd_all <- rbind(nd_all, nd[nd$id %in% keep, ])
    d_all <- rbind(d_all, d[d$id %in% keep, ])
    got <- got + length(keep)
  }
  nd_all$Tstar <- T_that(nd_all, P$c)
  list(nd = nd_all, d = d_all)
}

# ---------------------------------------------------------------------
# 4. Quy tắc xác nhận (Định nghĩa 2.5): trả về T_obs theo quy tắc A và B
# ---------------------------------------------------------------------
xac_nhan_1 <- function(t, y, c, ell) {
  ab <- y < c; TA <- Inf; TB <- Inf; run <- NA; first <- NA
  for (j in seq_along(t)) {
    if (ab[j]) {
      if (is.na(run)) run <- t[j]
      if (is.na(first)) first <- t[j]
      if (is.infinite(TA) && t[j] - run >= ell - 1e-9) TA <- t[j]
      if (is.infinite(TB) && t[j] - first >= ell - 1e-9) TB <- t[j]
    } else run <- NA
    if (is.finite(TA) && is.finite(TB)) break
  }
  c(TA = TA, TB = TB)
}
xac_nhan <- function(d, c, ell) {
  sp <- split(d, d$id)
  r <- t(vapply(sp, function(x) xac_nhan_1(x$t, x$y, c, ell), c(TA = 0, TB = 0)))
  data.frame(id = as.integer(names(sp)), TA = r[, 1], TB = r[, 2],
             tlast = vapply(sp, function(x) max(x$t), 0))
}

# ---------------------------------------------------------------------
# 5. Khớp mô hình và hậu nghiệm
# ---------------------------------------------------------------------
khop <- function(d, M2s = FALSE) {
  ctl <- lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200, returnObject = TRUE)
  f <- tryCatch(lme(y ~ t, random = ~ t | id, data = d, method = "REML", control = ctl),
                error = function(e) NULL)
  if (is.null(f)) return(NULL)
  out <- list(M2 = list(beta = fixef(f), Vb = vcov(f), D = as.matrix(getVarCov(f)),
                        sig = f$sigma, psi = NA, nu = 1))
  if (M2s) {
    f2 <- tryCatch(lme(y ~ t, random = ~ t | id, data = d, method = "REML", control = ctl,
                       correlation = corExp(form = ~ t | id, nugget = TRUE)),
                   error = function(e) NULL)
    if (!is.null(f2)) {
      cs <- coef(f2$modelStruct$corStruct, unconstrained = FALSE)
      out$M2s <- list(beta = fixef(f2), Vb = vcov(f2), D = as.matrix(getVarCov(f2)),
                      sig = f2$sigma, psi = unname(cs["range"]), nu = unname(cs["nugget"]),
                      p_lrt = tryCatch(anova(f, f2)$`p-value`[2], error = function(e) NA))
    }
  }
  out
}

# Hậu nghiệm (b_hat, V) cho từng người từ các lần đo t <= s.
# Trả về data.frame: id, mA, mB (trung bình hậu nghiệm của hệ số chặn, dốc của m_i),
# V00, V01, V11 (gồm cả Var(beta_hat)), ylast, tlast_s, n
hau_nghiem <- function(d, s, M) {
  ds <- d[d$t <= s + 1e-12, ]
  id <- ds$id; u <- unique(id)
  if (is.na(M$psi)) {  # sai số độc lập: công thức đóng vector hóa
    r <- ds$y - M$beta[1] - M$beta[2] * ds$t
    S0 <- as.vector(tapply(rep(1, nrow(ds)), id, sum)); S1 <- as.vector(tapply(ds$t, id, sum))
    S2 <- as.vector(tapply(ds$t^2, id, sum)); R0 <- as.vector(tapply(r, id, sum))
    R1 <- as.vector(tapply(ds$t * r, id, sum))
    Di <- solve(M$D); s2 <- M$sig^2
    a11 <- Di[1, 1] + S0 / s2; a12 <- Di[1, 2] + S1 / s2; a22 <- Di[2, 2] + S2 / s2
    det <- a11 * a22 - a12^2
    V00 <- a22 / det; V01 <- -a12 / det; V11 <- a11 / det
    bh0 <- (V00 * R0 + V01 * R1) / s2; bh1 <- (V01 * R0 + V11 * R1) / s2
  } else {             # có tương quan chuỗi: tính từng người
    k <- length(u); bh0 <- bh1 <- V00 <- V01 <- V11 <- numeric(k)
    sp <- split(ds, ds$id)
    for (i in seq_len(k)) {
      x <- sp[[i]]; Z <- cbind(1, x$t)
      E <- exp(-abs(outer(x$t, x$t, "-")) / M$psi)
      Rm <- M$nu * diag(nrow(x)) + (1 - M$nu) * E
      Sg <- Z %*% M$D %*% t(Z) + M$sig^2 * Rm
      Si <- solve(Sg)
      bh <- M$D %*% t(Z) %*% Si %*% (x$y - Z %*% M$beta)
      V <- M$D - M$D %*% t(Z) %*% Si %*% Z %*% M$D
      bh0[i] <- bh[1]; bh1[i] <- bh[2]; V00[i] <- V[1, 1]; V01[i] <- V[1, 2]; V11[i] <- V[2, 2]
    }
  }
  lastrow <- !duplicated(ds$id, fromLast = TRUE)
  data.frame(id = u, mA = M$beta[1] + bh0, mB = M$beta[2] + bh1,
             V00 = V00 + M$Vb[1, 1], V01 = V01 + M$Vb[1, 2], V11 = V11 + M$Vb[2, 2],
             ylast = ds$y[lastrow], n = as.vector(table(id)))
}

# pi_i(s, w) theo Định lý về dự báo động, dạng tử số trực tiếp:
#   pi = Phi2(z(s), -z(s+w); -r(s, s+w)) / Phi2(z(0), z(s); r(0, s)),   (s = 0: mẫu số = Phi(z(0)))
# vì với quỹ đạo affine, m(s) >= c và m(s+w) < c kéo theo m(0) >= c. Tử số không còn là
# hiệu của hai số gần bằng 1 nên ổn định về số khi nguy cơ nhỏ.
tinh_pi <- function(h, s, w, c) {
  mu <- function(x) h$mA + h$mB * x
  va <- function(x) h$V00 + 2 * x * h$V01 + x^2 * h$V11
  cv <- function(x1, x2) h$V00 + (x1 + x2) * h$V01 + x1 * x2 * h$V11
  z0 <- (mu(0) - c) / sqrt(va(0)); zs <- (mu(s) - c) / sqrt(va(s)); zw <- (mu(s + w) - c) / sqrt(va(s + w))
  tu <- pbinorm(zs, -zw, -cv(s, s + w) / sqrt(va(s) * va(s + w)))
  mau <- if (s == 0) pnorm(z0) else pbinorm(z0, zs, cv(0, s) / sqrt(va(0) * va(s)))
  p <- ifelse(mau < 1e-12, 1, tu / mau)
  pmin(pmax(p, 0), 1)
}

# pi^obs_i(s, w) (Thuật toán 2.2), quy tắc A, mô hình sai số độc lập
tinh_pobs <- function(d, h, s, w, M, P) {
  out <- numeric(nrow(h))
  sp <- split(d, d$id)
  for (i in seq_len(nrow(h))) {
    x <- sp[[as.character(h$id[i])]]
    hist <- x[x$t <= s + 1e-12, ]; fut <- x[x$t > s + 1e-12 & x$t <= s + w + 1e-12, ]
    nf <- nrow(fut); if (!nf) next
    tf <- fut$t
    mu <- h$mA[i] + h$mB[i] * tf
    Zf <- cbind(1, tf)
    Vm <- matrix(c(h$V00[i], h$V01[i], h$V01[i], h$V11[i]), 2)
    Sf <- Zf %*% Vm %*% t(Zf) + diag(M$sig^2, nf)
    L <- chol(Sf)
    Y <- matrix(rnorm(P$R * nf), P$R) %*% L + matrix(mu, P$R, nf, byrow = TRUE)
    # trạng thái chuỗi bất thường ở cuối lịch sử
    ab <- hist$y < P$c
    run0 <- NA
    if (ab[length(ab)]) { j <- length(ab); while (j > 1 && ab[j - 1]) j <- j - 1; run0 <- hist$t[j] }
    run <- rep(run0, P$R); ev <- rep(FALSE, P$R)
    for (k in seq_len(nf)) {
      a <- Y[, k] < P$c
      run <- ifelse(a, ifelse(is.na(run), tf[k], run), NA)
      ev <- ev | (a & !is.na(run) & tf[k] - run >= P$ell)
    }
    out[i] <- mean(ev)
  }
  out
}

# ---------------------------------------------------------------------
# 6. Chỉ số đánh giá
# ---------------------------------------------------------------------
auc <- function(p, y) {
  ok <- !is.na(p); p <- p[ok]; y <- y[ok]
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(p); (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
do_doc_hc <- function(p, y) {  # độ dốc hiệu chuẩn: hồi quy logistic y ~ logit(p)
  if (sum(y) < 2) return(NA_real_)
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  b <- tryCatch(coef(suppressWarnings(glm(y ~ lp, family = binomial)))[2], error = function(e) NA)
  unname(b)
}

# Chuẩn bị đánh giá tại một mốc s cho tập nguy cơ (người chưa có biến cố quan sát đến s,
# còn theo dõi sau s). TA: thời điểm xác nhận (Inf nếu không), tlast: lần đo cuối.
#  - y: có biến cố quan sát trong (s, s + w];  biet: biết tình trạng tại s + w
#  - nguy_co_km: 1 - S_KM(s + w | s), Kaplan-Meier với kiểm duyệt tại lần đo cuối
#  - wt: trọng số IPCW (Gerds và Schumacher 2006): người có biến cố trong cửa sổ có trọng số 1 / G(T-),
#    người không có biến cố và được theo dõi qua s + w có trọng số 1 / G(w), người bị kiểm duyệt trong
#    cửa sổ có trọng số 0; G là hàm sống của thời gian kiểm duyệt ước lượng bằng Kaplan-Meier.
chuan_bi_moc <- function(TA, tlast, s, w) {
  tg <- pmin(TA, tlast) - s; ev <- as.integer(TA <= tlast)
  y <- as.integer(TA <= s + w + 1e-9 & ev == 1)
  biet <- y == 1 | tlast >= s + w - 1e-9
  km <- survfit(Surv(tg, ev) ~ 1)
  Sw <- summary(km, times = w, extend = TRUE)$surv
  kc <- survfit(Surv(tg, 1 - ev) ~ 1)
  G <- stepfun(kc$time, c(1, kc$surv))
  wt <- ifelse(y == 1, 1 / pmax(G(tg - 1e-9), 1e-6), ifelse(biet, 1 / max(G(w - 1e-9), 1e-6), 0))
  list(y = y, biet = biet, nguy_co_km = 1 - Sw, wt = wt, n = length(TA))
}
# AUC phụ thuộc thời gian (tích lũy/động) có trọng số IPCW (Blanche và cs. 2013):
# ca bệnh = có biến cố trong cửa sổ, đối chứng = không có biến cố và được theo dõi qua s + w.
auc_ipcw <- function(p, cb) {
  ca <- cb$y == 1; dc <- cb$y == 0 & cb$biet
  if (!any(ca) || !any(dc)) return(NA_real_)
  pd <- sort(p[dc]); nd <- length(pd)
  f <- vapply(p[ca], function(x) (sum(pd < x) + 0.5 * sum(pd == x)) / nd, 0)
  sum(cb$wt[ca] * f) / sum(cb$wt[ca])
}
# Các chỉ số tại một mốc cho một phương pháp dự báo p (cùng thứ tự với cb)
chi_so_moc <- function(p, cb) {
  E <- sum(p); O_km <- cb$n * cb$nguy_co_km
  br <- sum(cb$wt * (cb$y - p)^2) / cb$n; br0 <- sum(cb$wt * (cb$y - cb$nguy_co_km)^2) / cb$n
  c(O_km = O_km, E = E, O_cu = sum(cb$y[cb$biet]), E_cu = sum(p[cb$biet]),
    auc = auc_ipcw(p, cb), brier = br, brier0 = br0)
}

# ---------------------------------------------------------------------
# 7. Landmark Cox và Cox nền (khớp trên tập huấn luyện)
# ---------------------------------------------------------------------
# Landmark Cox gộp các mốc (supermodel): hệ số chung, hàm nguy cơ nền riêng cho
# từng mốc. Biến dự báo được trừ trung bình để tránh tràn số khi tính xác suất.
cox_lm <- function(tr_ev, htr_list, S, w, var) {
  dd <- do.call(rbind, lapply(seq_along(S), function(k) {
    s <- S[k]; d <- merge(tr_ev, htr_list[[k]], by = "id"); d <- d[d$TA > s, ]
    d$tt <- pmin(d$TA, d$tlast, s + w) - s
    d$ev <- as.integer(d$TA <= s + w & d$TA <= d$tlast)
    d$x <- if (var == "y") d$ylast else d$mA + d$mB * s
    d$lm <- s
    d[d$tt > 0, c("id", "tt", "ev", "x", "lm")]
  }))
  Hs <- setNames(rep(0, length(S)), S); beta <- 0; xbar <- mean(dd$x)
  if (sum(dd$ev) >= 2) {
    f <- tryCatch(suppressWarnings(coxph(Surv(tt, ev) ~ x + strata(lm), data = dd)),
                  error = function(e) NULL)
    if (!is.null(f) && is.finite(coef(f))) {
      beta <- unname(coef(f)); xbar <- unname(f$means)
      bh <- basehaz(f, centered = TRUE)
      for (k in seq_along(S)) {
        b <- bh[bh$strata == paste0("lm=", S[k]) & bh$time <= w, ]
        Hs[k] <- if (nrow(b)) max(b$hazard) else 0
      }
      return(list(beta = beta, xbar = xbar, H = Hs))
    }
  }
  # dự phòng khi quá ít biến cố: mô hình rỗng, nguy cơ trung bình Kaplan-Meier theo mốc
  for (k in seq_along(S)) {
    d <- dd[dd$lm == S[k], ]
    if (sum(d$ev)) { km <- survfit(Surv(tt, ev) ~ 1, data = d)
      Hs[k] <- -log(max(summary(km, times = w, extend = TRUE)$surv, 1e-8)) }
  }
  list(beta = 0, xbar = xbar, H = Hs)
}
du_bao_lm <- function(m, s, x) {
  e <- exp(pmin(m$beta * (x - m$xbar), 50))
  1 - exp(-m$H[as.character(s)] * e)
}
cox_nen <- function(tr_ev, y0) {
  tt <- pmin(tr_ev$TA, tr_ev$tlast); ev <- as.integer(tr_ev$TA <= tr_ev$tlast)
  f <- suppressWarnings(coxph(Surv(tt, ev) ~ y0))
  bh <- basehaz(f, centered = TRUE)
  list(beta = unname(coef(f)), xbar = unname(f$means), Hf = stepfun(bh$time, c(0, bh$hazard)))
}

# ---------------------------------------------------------------------
# 8. Một lần lặp
# ---------------------------------------------------------------------
mot_lan <- function(P) {
  Ptr <- if (is.null(P$chon_tr)) P else modifyList(P, list(chon = P$chon_tr))
  tr <- sinh_nhom(P$N, Ptr); te <- sinh_nhom(P$Ntest, P)
  fit <- khop(tr$d, P$M2s); if (is.null(fit)) return(NULL)
  tr_ev <- xac_nhan(tr$d, P$c, P$ell); te_ev <- xac_nhan(te$d, P$c, P$ell)
  tr_y0 <- tr$d$y[!duplicated(tr$d$id)]; te_y0 <- te$d$y[!duplicated(te$d$id)]
  cxn <- cox_nen(tr_ev, tr_y0)
  te_tab <- merge(te$nd[, c("id", "Tstar")], te_ev, by = "id")
  te_tab$y0 <- te_y0[match(te_tab$id, te$d$id[!duplicated(te$d$id)])]
  htr_list <- lapply(P$s, function(s) hau_nghiem(tr$d, s, fit$M2))
  lmy <- cox_lm(tr_ev, htr_list, P$s, P$w, "y"); lmb <- cox_lm(tr_ev, htr_list, P$s, P$w, "blup")
  v <- c()
  for (s in P$s) {
    tg <- paste0("_s", s)
    hte <- hau_nghiem(te$d, s, fit$M2)
    tab <- merge(te_tab, hte, by = "id")
    tab$pi <- tinh_pi(tab, s, P$w, P$c)
    tab$pi_s <- if (!is.null(fit$M2s)) {
      h2 <- hau_nghiem(te$d, s, fit$M2s); tinh_pi(h2[match(tab$id, h2$id), ], s, P$w, P$c)
    } else NA_real_
    # (a) "oracle": tập T* > s, kết cục T* <= s + w, không kiểm duyệt
    o <- tab$Tstar > s; yo <- as.integer(tab$Tstar[o] <= s + P$w)
    v[paste0("or_O", tg)] <- sum(yo)
    v[paste0("or_E_pi", tg)] <- sum(tab$pi[o]); v[paste0("or_E_pi_s", tg)] <- sum(tab$pi_s[o])
    v[paste0("or_auc_pi", tg)] <- auc(tab$pi[o], yo); v[paste0("or_slope_pi", tg)] <- do_doc_hc(tab$pi[o], yo)
    # (b) thực tế: tập nguy cơ = chưa có biến cố quan sát (quy tắc A) đến s và còn theo dõi sau s
    tq <- tab[tab$TA > s & tab$tlast > s + 1e-9, ]
    cb <- chuan_bi_moc(tq$TA, tq$tlast, s, P$w)
    tq$pobs <- tinh_pobs(te$d, tq, s, P$w, fit$M2, P)
    tq$lmy <- du_bao_lm(lmy, s, tq$ylast)
    tq$lmb <- du_bao_lm(lmb, s, tq$mA + tq$mB * s)
    tq$cox <- 1 - exp(-(cxn$Hf(s + P$w) - cxn$Hf(s)) * exp(pmin(cxn$beta * (tq$y0 - cxn$xbar), 50)))
    v[paste0("n_R", tg)] <- nrow(tq); v[paste0("nguy_co_km", tg)] <- cb$nguy_co_km
    v[paste0("n_biet", tg)] <- sum(cb$biet)
    for (m in c("pi", "pi_s", "lmy", "lmb", "cox")) {
      p <- tq[[m]]
      cs <- if (all(is.na(p))) setNames(rep(NA_real_, 7), c("O_km", "E", "O_cu", "E_cu", "auc", "brier", "brier0")) else chi_so_moc(p, cb)
      v[paste0("tt_", names(cs), "_", m, tg)] <- cs
    }
    v[paste0("tt_auc_last", tg)] <- auc_ipcw(-tq$ylast, cb)
    # pi_obs dự báo biến cố QUAN SÁT với lịch đo thực tế (đã chứa kiểm duyệt), nên được so trực tiếp
    # với biến cố quan sát trên toàn tập nguy cơ, không cần trọng số
    co_do <- tq$id %in% unique(te$d$id[te$d$t > s + 1e-12 & te$d$t <= s + P$w + 1e-12])
    v[paste0("tt_O_pobs", tg)] <- sum(cb$y); v[paste0("tt_E_pobs", tg)] <- sum(tq$pobs)
    v[paste0("tt_auc_pobs", tg)] <- auc(tq$pobs, cb$y)
    v[paste0("tt_auc_pobs_co_do", tg)] <- auc(tq$pobs[co_do], cb$y[co_do])
    v[paste0("tt_brier_pobs", tg)] <- mean((tq$pobs - cb$y)^2)
    v[paste0("n_khong_do", tg)] <- sum(!co_do)
    # tập đánh giá nhỏ (cỡ gần với dữ liệu): độ dao động của O/E khi chỉ có khoảng n_nho người
    if (nrow(tq) > P$n_nho) {
      k <- sample(nrow(tq), P$n_nho); cbn <- chuan_bi_moc(tq$TA[k], tq$tlast[k], s, P$w)
      v[paste0("oe_nho_pi", tg)] <- cbn$nguy_co_km / mean(tq$pi[k])
      v[paste0("oe_cu_nho_pi", tg)] <- sum(cbn$y[cbn$biet]) / sum(tq$pi[k][cbn$biet])
    } else { v[paste0("oe_nho_pi", tg)] <- NA; v[paste0("oe_cu_nho_pi", tg)] <- NA }
  }
  # (c) xác nhận nhầm và độ trễ trên tập kiểm tra (không cần mô hình)
  never <- te_tab$Tstar > te_tab$tlast
  hit <- is.finite(te_tab$Tstar) & te_tab$Tstar > 0 & te_tab$Tstar <= te_tab$tlast
  dA <- (te_tab$TA - te_tab$Tstar)[hit & is.finite(te_tab$TA)]
  dB <- (te_tab$TB - te_tab$Tstar)[hit & is.finite(te_tab$TB)]
  # (d) so với dữ liệu: tích lũy biến cố (Kaplan-Meier, quy tắc A) tại 1 và 2 năm, tỷ suất /100 năm-người
  tgA <- pmin(te_tab$TA, te_tab$tlast); evA <- as.integer(te_tab$TA <= te_tab$tlast)
  kmA <- summary(survfit(Surv(tgA, evA) ~ 1), times = c(1, 2), extend = TRUE)$surv
  vc <- c(nham_A = mean(is.finite(te_tab$TA[never])), nham_B = mean(is.finite(te_tab$TB[never])),
          n_never = sum(never), n_hit = sum(hit),
          xn_A = mean(is.finite(te_tab$TA[hit])), xn_B = mean(is.finite(te_tab$TB[hit])),
          tre_A = if (length(dA)) median(dA) else NA, tre_B = if (length(dB)) median(dB) else NA,
          som_A = if (length(dA)) mean(dA < 0) else NA,
          km1_A = 1 - kmA[1], km2_A = 1 - kmA[2], ty_suat_A = 100 * sum(evA) / sum(tgA),
          tv_theo_doi = median(te_tab$tlast),
          nA_tr = sum(tr_ev$TA <= tr_ev$tlast), nB_tr = sum(tr_ev$TB <= tr_ev$tlast),
          sig_hat = fit$M2$sig, b1_hat = unname(fit$M2$beta[2]),
          m2s_ok = as.numeric(!is.null(fit$M2s)),
          psi_hat = if (!is.null(fit$M2s)) fit$M2s$psi else NA,
          nu_hat = if (!is.null(fit$M2s)) fit$M2s$nu else NA,
          p_lrt = if (!is.null(fit$M2s)) fit$M2s$p_lrt else NA)
  c(v, vc)
}

chay <- function(ten, B, seed) {
  P <- modifyList(P_CO_SO, KICH_BAN[[ten]])
  set.seed(seed)
  out <- vector("list", B); loi <- 0L; khong_khop <- 0L
  for (b in seq_len(B)) {
    r <- tryCatch(mot_lan(P), error = function(e) { message("lỗi lần ", b, ": ", conditionMessage(e)); loi <<- loi + 1L; NULL })
    if (!is.null(r)) out[[b]] <- r
    if (b %% 25 == 0) message(ten, ": ", b, "/", B, " lúc ", format(Sys.time(), "%H:%M:%S"))
  }
  ok <- !vapply(out, is.null, TRUE)
  kq <- do.call(rbind, out[ok])
  attr(kq, "so_lan_hong") <- c(tong = B, thanh_cong = sum(ok), loi = loi, khong_khop_duoc = B - sum(ok) - loi)
  kq
}

if (sys.nframe() == 0) {
  a <- commandArgs(TRUE)
  ten <- a[1]; B <- as.integer(a[2]); seed <- as.integer(a[3])
  dir.create("ket_qua", showWarnings = FALSE)
  t0 <- Sys.time()
  kq <- chay(ten, B, seed)
  saveRDS(kq, file.path("ket_qua", paste0(ten, ".rds")))
  message(ten, " xong: ", nrow(kq), " lần, ", round(difftime(Sys.time(), t0, units = "mins"), 1), " phút")
}
