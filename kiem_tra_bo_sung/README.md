# Kiểm tra bổ sung (mục 3.9 của luận văn)

`kiem_tra_bo_sung.R` dùng cùng cách khớp mô hình (`nlme`) và cùng cách tính nguy cơ (`mvtnorm::TVPACK`) như `xu_ly_du_lieu_ckd/phan_tich.R`. Khác ở chỗ tệp này khớp trên toàn bộ dữ liệu, không qua kiểm định chéo. Tệp tính:

1. Khớp lại M1, M2, M2s trên 182 người của nhóm phân tích dọc và trên toàn bộ 203 người, kể cả người chỉ có một lần đo (phân tích độ nhạy 9).
2. Mẫu số nhỏ nhất của công thức nguy cơ (Định lý 2.2) trên các tập nguy cơ.
3. So sánh xấp xỉ của Thuật toán 2.1 với công thức chính xác (Nhận xét 2.21), và xác suất trung bình đã mắc thật trên tập nguy cơ.
4. Kiểm định Shapiro–Wilk trên BLUP chuẩn hóa của M2.
5. Đếm mã ICD-10 E10–E14 trong nhóm mới mắc và nhóm phân tích dọc.

**Đầu vào:** thư mục `ket_qua/` do `xu_ly_du_lieu_ckd/chay_pipeline.R` tạo ra. Thư mục gồm `benh_nhan.csv`, `chi_so_theo_ngay.csv` và `chan_doan.csv`, là dữ liệu đã mã hóa giả danh nên không có trong kho mã. Nếu thiếu `chan_doan.csv` thì tệp bỏ qua phần 5.

**Chạy trong R (khoảng 15 giây):**

```r
THU_MUC_DU_LIEU <- "đường/dẫn/tới/xu_ly_du_lieu_ckd/ket_qua"
source("đường/dẫn/tới/kiem_tra_bo_sung/kiem_tra_bo_sung.R", encoding = "UTF-8")
```

Nếu không đặt `THU_MUC_DU_LIEU`, tệp dùng `../xu_ly_du_lieu_ckd/ket_qua`, tính từ thư mục làm việc.

**Chạy từ dòng lệnh:**

```
Rscript kiem_tra_bo_sung.R ../xu_ly_du_lieu_ckd/ket_qua
```

**Cần:** các gói `nlme` và `mvtnorm`. Kết quả trong luận văn chạy trên R 4.3.3 (nlme 3.1-164, mvtnorm 1.2-4); tham số M2 và M2s khớp được trùng với Bảng 4.4 của luận văn (R 4.5.2).

Tệp chỉ in số tổng hợp ra màn hình, không ghi dữ liệu người bệnh ra tệp.
