# ts-tools

Công cụ hỗ trợ Creo Elements/Direct Modeling: đọc cây cụm từ nhiều cửa sổ Creo, chọn cụm và xuất danh sách chi tiết. Chỉ đọc model, không sửa.

- `TS_Tools.exe`: phần mềm, tự cập nhật từ kho này.
- `version.txt`: phiên bản, mã SHA-256 của file exe, nội dung thay đổi.
- `ma_nguon/`: mã nguồn. Biên dịch bằng Mono:

```
cd ma_nguon
mcs -target:winexe -platform:anycpu -r:System.Windows.Forms -r:System.Drawing -r:System.Core -resource:tool.lsp,tool.lsp -codepage:utf8 -out:../TS_Tools.exe App.cs
```

Không đưa model, BOM hoặc dữ liệu công ty lên kho này vì kho ở chế độ công khai.
