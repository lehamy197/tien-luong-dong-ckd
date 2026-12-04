# Nghiên cứu mô phỏng (mục 2.11 và 4.9 của luận văn)

Thư mục này không chứa dữ liệu người bệnh. Mô phỏng chỉ dùng các tham số tổng hợp ước lượng từ dữ liệu (mô hình M1 trên nhóm phân tích dọc: trung bình và độ lệch chuẩn của hệ số chặn và độ dốc, tương quan giữa chúng, độ lệch chuẩn dao động trong người).

| Tệp | Nội dung |
|---|---|
| `mo_phong.R` | Cơ chế sinh dữ liệu, quy tắc xác nhận A/B, nguy cơ π, π^obs, landmark Cox, Cox với eGFR nền; 11 kịch bản S0–S10 |
| `mo_phong_mo_rong.R` | Khoảng tin cậy cho π (phương pháp delta); hàm nguy cơ và điểm cắt nhau của mô hình Cox |
| `mo_phong_bo_sung.R` | Kiểm tra công thức xác nhận nhầm, độ trễ chẩn đoán và giả định tỷ lệ nguy cơ |
| `tong_hop.R` | Tổng hợp kết quả thành `ket_qua_v2/tong_hop.txt` |
| `chay_tat_ca.R` | Chạy toàn bộ từ RStudio, song song trên nhiều lõi |

Cách chạy: mở `chay_tat_ca.R` trong RStudio, chọn *Session → Set Working Directory → To Source File Location*, rồi bấm **Source**. Nếu bị ngắt, bấm Source lại: phần đã có kết quả sẽ được bỏ qua.

Gói cần có: `nlme`, `survival` (có sẵn trong R); `mvtnorm` chỉ dùng để kiểm tra hàm phân phối chuẩn hai chiều tự viết. Hạt giống: S0 = 2026, S1 = 2027, ..., S10 = 2036; khoảng tin cậy 2041–2043; hai phần về mô hình Cox 8 và 11.
