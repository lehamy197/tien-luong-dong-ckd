# Thay đổi

## v1.1 (12/2026)

Mã xử lý và phân tích dữ liệu (`xu_ly_du_lieu_ckd/`): không thay đổi bước tính nào. Chỉ sửa chú thích và thông báo; tệp tóm tắt khi chạy cả quy trình đổi tên thành `tom_tat_so_lieu.txt`; khi chạy riêng `phan_tich.R` thì mở thẳng `ket_qua_phan_tich/tom_tat_phan_tich.txt`.

**Nghiên cứu mô phỏng (`mo_phong/`)**

- Thêm kịch bản S8b: như S8 (quỹ đạo cong), nhưng độ lệch chuẩn của hệ số $t^2$ ngẫu nhiên là 1,0, bằng ước lượng từ dữ liệu.
  - `mo_phong.R`: thêm một dòng `S8b = list(sd2 = 1.0)`.
  - `chay_tat_ca.R`: thêm hạt giống `S8b = 2037` và tên S8b vào danh sách chạy.
  - `tong_hop.R`: thêm nhãn của S8b.
  - Không dòng nào cũ bị sửa, nên S0–S10 cho đúng kết quả như v1.0.
- Thêm `ket_qua_tham_chieu/tong_hop.txt`: kết quả chạy lại toàn bộ trên R 4.5.2 (nlme 3.1-168, survival 3.8-3, mvtnorm 1.3-3). Kết quả này khớp mọi số mô phỏng trong luận văn.

**Kiểm tra bổ sung (`kiem_tra_bo_sung/`, mới)**

- `kiem_tra_bo_sung.R` dùng `nlme` và cách tính nguy cơ của `phan_tich.R`, khớp trên toàn bộ dữ liệu. Kết quả trong luận văn chạy trên R 4.3.3. Tệp này:
  - khớp lại M1, M2, M2s trên 182 người và trên 203 người (phân tích độ nhạy 9);
  - tính mẫu số nhỏ nhất của công thức nguy cơ;
  - so sánh xấp xỉ của Thuật toán 2.1 với công thức chính xác của Nhận xét 2.21;
  - kiểm định chuẩn trên BLUP chuẩn hóa;
  - đếm mã ICD-10 E10–E14.

## v1.0 (12/2026)

Bản công bố đầu tiên.
