# swineEval

**swineEval** เป็นแพ็กเกจภาษา R ที่พัฒนาด้วยหลักการเขียนโปรแกรมเชิงวัตถุ (Object-Oriented Programming: OOP) โดยผสานระบบ **S7**, **S3** และ **R6** สำหรับการตรวจสอบความถูกต้องของข้อมูลทางชีววิทยาของสุกร การประเมินสมรรถภาพการผลิตทั้งรายชุดการผลิต (`batch_id`) และรายฟาร์ม (`farm_id`) พร้อมค่า **Mean, SD และ %CV ของฟาร์ม** รวมถึงการตรวจสอบเทียบเกณฑ์มาตรฐานจากทั้งวัตถุ `SwineBatch`, `data.frame`, ไฟล์ `.csv` และไฟล์ Excel (`.xlsx`/`.xls`)

## การติดตั้ง (Installation)

```r
# 1. ติดตั้งแพ็กเกจที่จำเป็น (รวมถึง readxl สำหรับอ่านไฟล์ Excel)
install.packages(c("S7", "R6", "readxl", "pak"))

# 2. ติดตั้งแพ็กเกจ swineEval จากไฟล์ .tar.gz
install.packages("swineEval_0.1.2.tar.gz", repos = NULL, type = "source")

# 3. ติดตั้งแพ็กเกจ swineEval จาก GibHub
pak::pak("nhomwo/swineEval") #  ติดตั้งแพ็กเกจจาก GibHub
```

## ตัวอย่างการใช้งาน (Quick Start)

```r
library(swineEval)
packageVersion("swineEval")
citation("swineEval")

# 1. อ่านไฟล์ Excel ก่อนแล้วค่อยส่งเข้า audit_batch()
df_xl <- read_swine_excel("pig_performance.xlsx")

# ส่งชื่อไฟล์ Excel เข้า audit_batch() โดยตรง
rep_xl <- audit_batch(df_xl)
#วิเคราะห์ไฟล์ Excel (เช่น pig_performance.xlsx) ได้โดยตรง
rep_xl <- audit_batch("pig_performance.xlsx")

print(rep_xl)
summary(rep_xl)

# สามารถตั้งค่า Benchmark ได้
rep_xl2 <- audit_batch(df_xl, min_adg = 0.85, max_fcr = 2.55, max_mort = 3.0)
print(rep_xl2)
summary(rep_xl2)

# 2. อ่านด้วย readxl::read_excel() โดยตรง (ระบบจะ trim ชื่อคอลัมน์ให้อัตโนมัติ)
df_raw <- readxl::read_excel("pig_performance.xlsx")
print(audit_batch(df_raw))

# 3. บันทึกเข้า R6 HerdAuditLogger
logger <- HerdAuditLogger$new("KU Swine Complex")
logger$log_from_excel("pig_performance.xlsx")
logger$to_data_frame()
logger$get_alerts()

# 4. วิเคราะห์แยกตาม batch_id (แสดงตารางรายรุ่น + ตาราง Mean, SD และ %CV รายฟาร์ม)
perf_batch <- swineEval("pig_performance.xlsx", by = "batch_id")
print(perf_batch)
perf_batch$farm_summary        # ดูเฉพาะตาราง Mean, SD และ %CV ของแต่ละฟาร์ม

# 5. วิเคราะห์แยกตาม farm_id (แสดงสมรรถภาพรวมฟาร์ม + Mean, SD และ %CV)
perf_farm <- swineEval("pig_performance.xlsx", by = "farm_id")
print(perf_farm)
```
