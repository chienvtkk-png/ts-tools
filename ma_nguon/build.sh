#!/bin/sh
# Bien dich voi thu vien tham chieu .NET Framework 4.5 (can goi mono-devel), KHONG dung thu vien mac dinh cua Mono.
R=/usr/lib/mono/4.5-api
exec mcs -target:winexe -platform:anycpu -nostdlib -noconfig -r:$R/mscorlib.dll -r:$R/System.dll -r:$R/System.Core.dll -r:$R/System.IO.Compression.dll -r:$R/System.Drawing.dll -r:$R/System.Windows.Forms.dll -resource:tool.lsp,tool.lsp -resource:gan.lsp,gan.lsp -resource:khung.lsp,khung.lsp -resource:xuat.lsp,xuat.lsp -resource:noi.lsp,noi.lsp -resource:khoidong.lsp,khoidong.lsp -resource:chung.lsp,chung.lsp -resource:tab.lsp,tab.lsp -resource:tab2d.lsp,tab2d.lsp -resource:them.lsp,them.lsp -resource:dien.lsp,dien.lsp -resource:viec.lsp,viec.lsp -resource:app.ico,app.ico -win32icon:app.ico -codepage:utf8 "$@"
