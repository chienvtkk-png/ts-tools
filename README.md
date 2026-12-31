# TKC Design Tools

Công cụ hỗ trợ Creo Elements/Direct Modeling: đọc cây cụm từ nhiều cửa sổ Creo, chọn cụm và xuất danh sách chi tiết. Gán vật liệu cho chi tiết khi người dùng bấm Ghi vào Creo; các chức năng khác chỉ đọc model.

- `TS_Tools.exe`: phần mềm TKC Design Tools. Giữ tên file này trên kho vì các bản đã cài tải cập nhật theo tên đó; khi chạy, phần mềm tự đổi thành `TKC Design Tools.exe`.
- `version.txt`: phiên bản, mã SHA-256 của file exe, nội dung thay đổi.
- `ma_nguon/`: mã nguồn. Biên dịch bằng Mono (gói `mono-devel`), luôn dùng thư viện tham chiếu .NET 4.5 trong `build.sh`:

```
cd ma_nguon
sh build.sh -out:../TS_Tools.exe App.cs Xlsx.cs Mat.cs Gom.cs Loai.cs Khung.cs
```

Không đưa model, BOM hoặc dữ liệu công ty lên kho này vì kho ở chế độ công khai.

## Cài trên máy mới

1. Trên máy đang dùng: mở TKC Design Tools > bước Cài đặt > **Bộ cài máy khác**, lưu ra một file `.exe` (có sẵn khung tên, vật liệu của công ty).
2. Chép file đó sang máy mới, bấm đúp, bấm **Cài đặt**.

`TS_Tools.exe` trên kho này cũng cài được như vậy nhưng chỉ có bảng mẫu, không có dữ liệu công ty. Không đưa bộ cài tạo ở bước 1 lên kho.
