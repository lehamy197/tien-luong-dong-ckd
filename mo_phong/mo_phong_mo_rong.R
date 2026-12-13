# =====================================================================
#  mo_phong_mo_rong.R --- Kiểm tra số cho hai kết quả bổ sung của Chương 2
#   (3) Khoảng tin cậy cho pi_i(s, w) bằng phương pháp delta
#       (Định lý "khoảng tin cậy cho nguy cơ"): độ phủ khi tham số được ước lượng.
#   (4) Mô hình Cox khi có độ dốc ngẫu nhiên (Mệnh đề "độ dốc ngẫu nhiên"):
#       kiểm tra công thức giới hạn của hàm nguy cơ và điểm cắt nhau của hai
#       hàm nguy cơ với tham số lấy từ dữ liệu.
#  Không dùng dữ liệu bệnh nhân.
#  Chạy: Rscript mo_phong_mo_rong.R ktc <kịch_bản> <số_lần_lặp> <hạt_giống>
#        Rscript mo_phong_mo_rong.R cox
#  Kết quả: ket_qua/ktc_<kịch_bản>.rds, ket_qua/cox_doc.rds
# =====================================================================
source("mo_phong.R", encoding = "UTF-8")
dir.create("ket_qua", showWarnings = FALSE)

# ---------------------------------------------------------------------
# (3) Khoảng tin cậy cho pi
# ---------------------------------------------------------------------
# Tham số hóa không ràng buộc giống nlme (apVar, natural = TRUE):
#   eta = (beta0, beta1, log sd0, log sd1, log((1 + r)/(1 - r)), log sigma)
eta_ra_M <- function(eta) {
  sd0 <- exp(eta[3]); sd1 <- exp(eta[4]); r <- tanh(eta[5] / 2)
  list(beta = eta[1:2], Vb = matrix(0, 2, 2),
       D = matrix(c(sd0^2, r * sd0 * sd1, r * sd0 * sd1, sd1^2), 2),
       sig = exp(eta[6]), psi = NA, nu = 1)
}
eta_that <- function(P) c(P$b0, P$b1, log(P$sd0), log(P$sd1),
                          log((1 + P$rho01) / (1 - P$rho01)), log(P$sig))

pi_eta <- function(eta, d, s, P) {
  h <- hau_nghiem(d, s, eta_ra_M(eta))
  data.frame(id = h$id, p = tinh_pi(h, s, P$w, P$c))
}

# Một lần lặp: khớp M2 trên tập huấn luyện, tính pi và KTC 95% cho tập kiểm tra
mot_lan_ktc <- function(P) {
  Ptr <- if (is.null(P$chon_tr)) P else modifyList(P, list(chon = P$chon_tr))
  tr <- sinh_nhom(P$N, Ptr); te <- sinh_nhom(P$Ntest, P)
  ctl <- lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200, returnObject = TRUE)
  f <- tryCatch(lme(y ~ t, random = ~ t | id, data = tr$d, method = "REML", control = ctl),
                error = function(e) NULL)
  if (is.null(f) || !is.matrix(f$apVar)) return(NULL)
  eh <- c(unname(fixef(f)), unname(attr(f$apVar, "Pars")))
  Sg <- matrix(0, 6, 6); Sg[1:2, 1:2] <- as.matrix(vcov(f)); Sg[3:6, 3:6] <- f$apVar
  e0 <- eta_that(P)
  bang <- c(1e-4, 0.01, 0.1, 1)          # các khoảng của pi thật
  out <- c()
  for (s in P$s) {
    ph <- pi_eta(eh, te$d, s, P); p0 <- pi_eta(e0, te$d, s, P)
    lg <- function(p) qlogis(pmin(pmax(p, 1e-12), 1 - 1e-12))
    G <- matrix(0, nrow(ph), 6)
    for (k in 1:6) {
      hk <- 1e-4 * max(1, abs(eh[k])); ep <- eh; em <- eh; ep[k] <- ep[k] + hk; em[k] <- em[k] - hk
      G[, k] <- (lg(pi_eta(ep, te$d, s, P)$p) - lg(pi_eta(em, te$d, s, P)$p)) / (2 * hk)
    }
    se <- sqrt(rowSums((G %*% Sg) * G))
    lo <- plogis(lg(ph$p) - 1.96 * se); hi <- plogis(lg(ph$p) + 1.96 * se)
    ok <- ph$p > 1e-8 & ph$p < 1 - 1e-8
    phu <- p0$p >= lo & p0$p <= hi
    for (b in 1:3) {
      sel <- ok & p0$p >= bang[b] & p0$p < bang[b + 1]
      tg <- paste0("s", s, "_b", b)
      out[paste0("n_", tg)] <- sum(sel)
      out[paste0("phu_", tg)] <- sum(phu[sel])
      out[paste0("rong_", tg)] <- sum((hi - lo)[sel])
      out[paste0("lech_", tg)] <- sum((ph$p - p0$p)[sel])
    }
    # số biến cố kỳ vọng E trên tập T* > s (cùng một bộ tham số cho mọi người)
    Ts <- te$nd$Tstar[match(ph$id, te$nd$id)]
    R <- Ts > s
    gE <- colSums((ph$p * (1 - ph$p) * G)[R, , drop = FALSE])
    Eh <- sum(ph$p[R]); E0 <- sum(p0$p[R])
    seE <- sqrt(drop(t(gE) %*% Sg %*% gE))
    tg <- paste0("s", s)
    out[paste0("E0_", tg)] <- E0; out[paste0("Eh_", tg)] <- Eh; out[paste0("seE_", tg)] <- seE
    out[paste0("phuE_", tg)] <- as.numeric(E0 >= Eh * exp(-1.96 * seE / Eh) & E0 <= Eh * exp(1.96 * seE / Eh))
    # tập nhỏ cỡ n_nho (gần cỡ tập nguy cơ của dữ liệu): tỷ số se(E) / căn E
    k <- sample(which(R), min(P$n_nho, sum(R)))
    gEn <- colSums((ph$p * (1 - ph$p) * G)[k, , drop = FALSE])
    out[paste0("Eh_nho_", tg)] <- sum(ph$p[k]); out[paste0("seE_nho_", tg)] <- sqrt(drop(t(gEn) %*% Sg %*% gEn))
  }
  out
}

chay_ktc <- function(ten, B, seed) {
  P <- modifyList(P_CO_SO, KICH_BAN[[ten]]); P$Ntest <- 500
  set.seed(seed)
  out <- vector("list", B); loi <- 0L
  for (b in seq_len(B)) {
    r <- tryCatch(mot_lan_ktc(P), error = function(e) { message("lỗi lần ", b, ": ", conditionMessage(e)); loi <<- loi + 1L; NULL })
    if (!is.null(r)) out[[b]] <- r
    if (b %% 25 == 0) message("ktc ", ten, ": ", b, "/", B, " lúc ", format(Sys.time(), "%H:%M:%S"))
  }
  ok <- !vapply(out, is.null, TRUE)
  kq <- do.call(rbind, out[ok])
  # lần lặp bị bỏ: lỗi, hoặc nlme không tính được hiệp phương sai xấp xỉ (apVar) của tham số phương sai
  attr(kq, "so_lan_hong") <- c(tong = B, thanh_cong = sum(ok), loi = loi, khong_co_apVar = B - sum(ok) - loi)
  kq
}

# ---------------------------------------------------------------------
# (4) Hàm nguy cơ của T* khi có độ dốc ngẫu nhiên, dự báo tại s = 0 từ một lần đo nền
# ---------------------------------------------------------------------
# Hậu nghiệm của (A, B) = (m_i(0), độ dốc) khi biết một lần đo Y0 tại t = 0
hau_nghiem_1 <- function(Y0, P) {
  D <- matrix(c(P$sd0^2, P$rho01 * P$sd0 * P$sd1, P$rho01 * P$sd0 * P$sd1, P$sd1^2), 2)
  k <- D[, 1] / (D[1, 1] + P$sig^2)
  mu <- c(P$b0, P$b1) + k * (Y0 - P$b0)
  V <- D - outer(D[, 1], D[, 1]) / (D[1, 1] + P$sig^2)
  list(mu = mu, V = V)
}
# S(t) = P(A >= c, A + B t >= c) và mật độ f(t) = -S'(t), tính bằng tích phân một chiều theo a = A - c
S_f <- function(t, hn, c) {
  mA <- hn$mu[1] - c; sA <- sqrt(hn$V[1, 1])
  kB <- hn$V[1, 2] / hn$V[1, 1]; sB <- sqrt(hn$V[2, 2] - hn$V[1, 2]^2 / hn$V[1, 1])
  mB <- function(a) hn$mu[2] + kB * (a - mA)          # E(B | A - c = a)
  lo <- max(0, mA - 12 * sA); hi <- mA + 12 * sA
  tp <- function(g, a, b) integrate(g, a, b, rel.tol = 1e-10, abs.tol = 0, subdivisions = 2000)$value
  gS <- function(a) dnorm(a, mA, sA) * pnorm((mB(a) + a / t) / sB)
  cat1 <- min(hi, lo + 30 * t * sB)                    # tách đoạn gần 0, nơi Phi đổi nhanh khi t nhỏ
  S <- tp(gS, lo, cat1) + (if (hi > cat1) tp(gS, cat1, hi) else 0)
  # f(t) viết theo u = a / t: f = int p_A(t u) phi((m_B(t u) + u) / s_B) / s_B * u du
  gf <- function(u) dnorm(t * u, mA, sA) * dnorm((mB(t * u) + u) / sB) / sB * u
  m0 <- hn$mu[2] - kB * mA
  ua <- max(0, lo / t, (-12 * sB - m0) / (1 + kB * t)); ub <- min(hi / t, (12 * sB - m0) / (1 + kB * t))
  f <- if (ub > ua) tp(gf, ua, ub) else 0
  c(S = S, f = f, h = f / S)
}
# Giới hạn theo Mệnh đề (trường hợp A và B độc lập có điều kiện)
gioi_han <- function(hn, c) {
  mA <- hn$mu[1] - c; sA <- sqrt(hn$V[1, 1]); mB <- hn$mu[2]; sB <- sqrt(hn$V[2, 2])
  x <- mA / sA; psi <- function(y) y * pnorm(y) + dnorm(y)
  c(h0 = dnorm(x) / (sA * pnorm(x)) * sB * psi(-mB / sB),
    kappa = dnorm(mB / sB) / sB * sA * psi(x) / (pnorm(x) * pnorm(mB / sB)))
}

kiem_tra_cox <- function() {
  c0 <- 60
  # (a) A, B độc lập (rho01 = 0): so sánh với công thức giới hạn
  Pd <- modifyList(P_CO_SO, list(rho01 = 0))
  a <- NULL
  for (Y0 in c(62, 65, 70, 80)) {
    hn <- hau_nghiem_1(Y0, Pd); gh <- gioi_han(hn, c0)
    h_nho <- S_f(1e-3, hn, c0)["h"]; h_lon <- S_f(2000, hn, c0)["h"] * 2000^2
    a <- rbind(a, data.frame(Y0 = Y0, h0_ct = gh["h0"], h0_so = h_nho,
                             kappa_ct = gh["kappa"], kappa_so = h_lon))
  }
  # (b) tham số từ dữ liệu (M1 trên nhóm phân tích dọc): hàm nguy cơ theo thời gian và điểm cắt nhau
  tt <- c(0.25, 0.5, 1, 2, 3, 5, 10, 20, 40)
  Y0s <- c(62, 65, 70, 75, 80)
  H <- sapply(Y0s, function(Y0) { hn <- hau_nghiem_1(Y0, P_CO_SO); sapply(tt, function(t) S_f(t, hn, c0)["h"]) })
  dimnames(H) <- list(t = tt, Y0 = Y0s)
  cat_nhau <- function(y1, y2) {
    h1 <- hau_nghiem_1(y1, P_CO_SO); h2 <- hau_nghiem_1(y2, P_CO_SO)
    g <- function(t) log(S_f(t, h1, c0)["h"]) - log(S_f(t, h2, c0)["h"])
    tryCatch(uniroot(g, c(0.05, 500), tol = 1e-6)$root, error = function(e) NA)
  }
  cn <- data.frame(Y0_1 = c(62, 65, 65, 70), Y0_2 = c(70, 70, 80, 80))
  cn$t_cat_nhau <- mapply(cat_nhau, cn$Y0_1, cn$Y0_2)
  # (c) kiểm tra S(t) bằng mô phỏng trực tiếp (A, B) từ hậu nghiệm
  set.seed(11); hn <- hau_nghiem_1(65, P_CO_SO)
  Z <- matrix(rnorm(4e5), ncol = 2) %*% chol(hn$V) + matrix(hn$mu, 2e5, 2, byrow = TRUE)
  mc <- sapply(c(1, 3, 10), function(t) c(t = t, S_mc = mean(Z[, 1] >= c0 & Z[, 1] + Z[, 2] * t >= c0),
                                          S_ct = S_f(t, hn, c0)[["S"]]))
  list(gioi_han = a, H = H, cat_nhau = cn, kiem_tra_S = t(mc))
}

if (sys.nframe() == 0) {
  a <- commandArgs(TRUE)
  if (a[1] == "ktc") {
    ten <- a[2]; B <- as.integer(a[3]); seed <- as.integer(a[4]); t0 <- Sys.time()
    kq <- chay_ktc(ten, B, seed)
    saveRDS(kq, file.path("ket_qua", paste0("ktc_", ten, ".rds")))
    message("ktc ", ten, " xong: ", nrow(kq), " lần, ", round(difftime(Sys.time(), t0, units = "mins"), 1), " phút")
  } else if (a[1] == "cox") {
    kq <- kiem_tra_cox(); saveRDS(kq, file.path("ket_qua", "cox_doc.rds")); print(kq)
  }
}
