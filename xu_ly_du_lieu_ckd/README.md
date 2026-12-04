# Xử lý và phân tích dữ liệu bệnh thận mạn ở người đái tháo đường

Mã nguồn R kèm luận văn thạc sĩ *Tiên lượng động cho biến cố định nghĩa bởi ngưỡng và ứng dụng cho bệnh thận mạn ở người đái tháo đường* (Toán ứng dụng, Trường Đại học Khoa học Tự nhiên, ĐHQGHN, 2026).

Bộ mã đọc tệp kết quả xét nghiệm (`.xlsx`) và bệnh án in (`.pdf`) của từng người bệnh, ghép và làm sạch, tính eGFR, xác định biến cố, chọn đối tượng, **mã hóa giả danh**, rồi khớp mô hình và đánh giá dự báo. **Kho mã này không chứa dữ liệu người bệnh**, và không chứa bảng nối mã nghiên cứu với mã bệnh nhân.

## 1. Chuẩn bị

1. Cài R ≥ 4.2 và RStudio.
2. Cài gói một lần:
   ```r
   install.packages(c("readxl", "pdftools", "dplyr", "tidyr", "stringr", "stringi",
                      "purrr", "readr", "lubridate", "tibble", "writexl",
                      "nlme", "survival", "mvtnorm", "openssl"))
   ```
3. Xếp dữ liệu như sau (tên mỗi tệp là mã bệnh nhân của bệnh viện):
   ```
   xu_ly_du_lieu_ckd/
   ├── chay_nhanh.R               ← tệp để chạy (gọi lần lượt các bước bên dưới)
   ├── sap_xep_file.R             ← bước 0: sắp xếp tệp gốc theo bệnh nhân
   ├── chay_pipeline.R            ← bước 1: xử lý dữ liệu, mã hóa giả danh
   ├── ham_xu_ly.R                ← các hàm xử lý dữ liệu
   ├── phan_tich.R                ← bước 2: khớp mô hình và đánh giá dự báo
   ├── chan_doan_loi.R            ← báo cáo kiểm tra chất lượng, chỉ gồm số đếm
   ├── kiem_tra_thu_cong_1.R      ← chọn ngẫu nhiên hồ sơ để đối chiếu thủ công
   ├── kiem_tra_thu_cong_2.R      ← tổng hợp kết quả đối chiếu thủ công
   ├── bang_anh_xa_xet_nghiem.csv ← sửa được: tên xét nghiệm → mã chuẩn, đơn vị, khoảng hợp lý
   ├── bang_nhom_thuoc.csv        ← sửa được: hoạt chất → nhóm thuốc
   └── du_lieu_goc/               ← KHÔNG có trong kho mã
       ├── xet_nghiem/  <mã bệnh nhân>.xlsx, ...
       └── benh_an/     <mã bệnh nhân>.pdf,  ...
   ```

## 2. Chạy

Mở `chay_nhanh.R`, đặt `CHE_DO <- "toan_bo"` (hoặc `"thu"` để chạy thử), rồi bấm **Source**. Toàn bộ xử lý diễn ra trên máy người dùng; dữ liệu không được gửi đi đâu.

Sau khi chạy, nên xem `kiem_tra_chat_luong.csv` và `xet_nghiem_chua_anh_xa.csv` trong `ket_qua/`. Nếu có tên xét nghiệm chưa ánh xạ, thêm một dòng vào `bang_anh_xa_xet_nghiem.csv` rồi chạy lại.

Mã nghiên cứu được sinh bằng bộ sinh số ngẫu nhiên an toàn (gói `openssl`), nên không thể tái tạo bảng nối từ mã nguồn. Khi chạy lại, chương trình dùng lại khóa đã có trong thư mục khóa để mã nghiên cứu không đổi.

## 3. Kết quả

- `ket_qua/`: dữ liệu đã mã hóa giả danh, mỗi bảng một tệp (`benh_nhan.csv`, `chi_so_theo_ngay.csv`, `du_lieu_phan_tich_doc.csv`, `xet_nghiem_dai.csv`, `luot_kham.csv`, `chan_doan.csv`, `thuoc.csv`, `so_do_loc.csv`, `kiem_tra_chat_luong.csv`, ...). Vẫn là dữ liệu mức người bệnh: **không công bố**.
- `ket_qua_phan_tich/`: bảng và hình của luận văn, cùng tệp tóm tắt chỉ có số tổng hợp.
- `khoa_lien_ket_KHONG_CHIA_SE/`: bảng nối mã nghiên cứu với mã bệnh nhân. **Không gửi, không tải lên, không đưa vào luận văn.**

## 4. Các định nghĩa chính

- **eGFR:** CKD-EPI 2021 dựa trên creatinin, không dùng hệ số chủng tộc.
- **Bất thường kéo dài (trên 90 ngày):**
  - **Quy tắc A:** hai lần eGFR < 60 cách nhau ≥ 90 ngày, *không* có lần bình thường xen giữa.
  - **Quy tắc B:** như A nhưng cho phép lần bình thường xen giữa (có thêm phiên bản giới hạn khoảng cách 90–365 ngày).
- **Bối cảnh cấp tính:** chủ yếu là lần đo trong lượt cấp cứu hoặc nội trú, hoặc do khoa khác khoa khám bệnh chỉ định (định nghĩa đầy đủ ở Chương 3 của luận văn). Các lần đo này bị loại khi xác định biến cố và khớp mô hình, nhưng vẫn giữ trong dữ liệu.
- **t0:** ngày đầu tiên có eGFR ngoài bối cảnh cấp tính.
- **Mô hình:** M1 (hệ số chặn và độ dốc ngẫu nhiên), M2 (thêm tuổi, giới), M2s (M2 có tương quan chuỗi), M3 (thêm HbA1c); M2 khớp trên nhóm phân tích dọc và dự báo cho nhóm tiên lượng mới mắc.

## 5. Giới hạn đã biết

- Bộ đọc PDF được viết theo mẫu phiếu của phần mềm quản lý bệnh viện nơi lấy dữ liệu; với mẫu phiếu khác cần sửa hàm đọc và xem `kiem_tra_chat_luong.csv`.
- Tử vong chỉ ghi nhận được khi có giấy ra viện hoặc giấy báo tử trong hồ sơ.
- Việc gán mã bệnh nhân cho từng trang PDF không có kiểm tra trực tiếp; các tệp `kiem_tra_thu_cong_1.R` và `kiem_tra_thu_cong_2.R` hỗ trợ đối chiếu thủ công một mẫu ngẫu nhiên.
