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

# 1. คำนวณ Performance แยกตาม batch_id หรือ farm_id พร้อมค่า Mean, SD และ %CV ของฟาร์ม
perf_batch <- swineEval("pig_performance.xlsx", by = "batch_id")
print(perf_batch)
perf_batch$farm_summary   # ตาราง Mean, SD และ %CV ของแต่ละฟาร์ม

perf_farm <- swineEval("pig_performance.xlsx", by = "farm_id")
print(perf_farm)
as.data.frame(perf_farm)

# สามารถใช้ eval_performance() ซึ่งเป็นฟังก์ชันเดียวกันได้เช่นกัน
eval_performance("pig_performance.xlsx", by = "farm_id")

# 2. ประเมินจากวัตถุ SwineBatch หลายรุ่นผ่าน as.data.frame() และ audit_batch()
b1 <- SwineBatch(
  batch_id = "B2026-01", farm_id = "KU-01",
  n_start = 200, n_end = 196, days = 100,
  initial_wt = 25.0, final_wt = 113.0, total_feed = 43100
)
b2 <- SwineBatch(
  batch_id = "B2026-02", farm_id = "KU-01",
  n_start = 200, n_end = 190, days = 105,
  initial_wt = 25.0, final_wt = 108.0, total_feed = 43100
)
a <- as.data.frame(b1, b2)
rep1 <- audit_batch(a)
print(rep1)
summary(rep1)
```
