# ts-tools

Công cụ hỗ trợ Creo Elements/Direct Modeling: đọc cây cụm từ nhiều cửa sổ Creo, chọn cụm và xuất danh sách chi tiết. Chỉ đọc model, không sửa.

- `TS_Tools.exe`: phần mềm, tự cập nhật từ kho này.
- `version.txt`: phiên bản, mã SHA-256 của file exe, nội dung thay đổi.
- `ma_nguon/`: mã nguồn. Biên dịch bằng Mono (gói `mono-devel`), luôn dùng thư viện tham chiếu .NET 4.5 trong `build.sh`:

```
cd ma_nguon
sh build.sh -out:../TS_Tools.exe App.cs Xlsx.cs
```

Không đưa model, BOM hoặc dữ liệu công ty lên kho này vì kho ở chế độ công khai.
