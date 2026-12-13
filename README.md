# Tiên lượng động cho biến cố định nghĩa bởi ngưỡng: mã nguồn

Mã nguồn R kèm luận văn thạc sĩ *Tiên lượng động cho biến cố định nghĩa bởi ngưỡng và ứng dụng cho bệnh thận mạn ở người đái tháo đường* (Lê Hà My; người hướng dẫn: TS. Nguyễn Trọng Hiếu; chuyên ngành Toán ứng dụng, Trường Đại học Khoa học Tự nhiên, Đại học Quốc gia Hà Nội, 2026).

**Kho mã này không chứa dữ liệu người bệnh**: không có hồ sơ gốc, không có dữ liệu đã mã hóa giả danh, và không có bảng nối mã nghiên cứu với mã bệnh nhân. Nghiên cứu mô phỏng chạy lại được hoàn toàn từ mã nguồn; phần xử lý, phân tích dữ liệu và các kiểm tra bổ sung chỉ chạy được khi có dữ liệu.

## Cấu trúc

| Thư mục | Nội dung | Mục trong luận văn |
|---|---|---|
| [`xu_ly_du_lieu_ckd/`](xu_ly_du_lieu_ckd/) | Xử lý hồ sơ (PDF, Excel) thành dữ liệu dọc đã mã hóa giả danh; khớp mô hình hỗn hợp tuyến tính, dự báo động và đánh giá dự báo | Chương 3; mục 4.1–4.8 |
| [`mo_phong/`](mo_phong/) | Nghiên cứu mô phỏng, 12 kịch bản (S0–S10 và S8b) | Mục 2.11 và 4.9 |
| [`kiem_tra_bo_sung/`](kiem_tra_bo_sung/) | Kiểm tra bổ sung: phân tích độ nhạy 9, mẫu số nhỏ nhất của công thức nguy cơ, so sánh với công thức chính xác của Nhận xét 2.21 | Mục 3.9; mục 4.6, 4.8 |

Hướng dẫn chạy chi tiết nằm trong tệp README của từng thư mục.

## Môi trường

R 4.5.2 (riêng `kiem_tra_bo_sung/` chạy trên R 4.3.3). Các gói chính: `nlme`, `survival`, `mvtnorm`; xử lý dữ liệu dùng thêm `pdftools`, `readxl`, `dplyr`, `tidyr`, `stringr`, `stringi`, `purrr`, `readr`, `lubridate`, `openssl`.

Phiên bản đầy đủ của từng gói được liệt kê ở Phụ lục C của luận văn.

## Các phiên bản

- **v1.1** (12/2026): bản dùng cho luận văn nộp bảo vệ. Thêm kịch bản mô phỏng S8b, thêm thư mục `kiem_tra_bo_sung/`, thêm kết quả mô phỏng tham chiếu. Mã xử lý và phân tích dữ liệu chỉ sửa chú thích, không thay đổi bước tính nào. Chi tiết trong [`CHANGELOG.md`](CHANGELOG.md).
- **v1.0** (12/2026): bản công bố đầu tiên.

Mỗi phiên bản được lưu trữ trên Zenodo với một DOI riêng.

## Trích dẫn

Lê Hà My (2026). *Tiên lượng động cho biến cố định nghĩa bởi ngưỡng và ứng dụng cho bệnh thận mạn ở người đái tháo đường*. Luận văn thạc sĩ Toán ứng dụng, Trường Đại học Khoa học Tự nhiên, Đại học Quốc gia Hà Nội.
