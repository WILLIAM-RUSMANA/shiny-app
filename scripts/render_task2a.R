knitr::knit("Task2A_Data_Processing.Rmd", output = "Task2A_Data_Processing.md", quiet = TRUE)
md <- paste(readLines("Task2A_Data_Processing.md", encoding = "UTF-8"), collapse = "\n")
md <- sub("^---\\s*\\n.*?\\n---\\s*\\n", "", md)
body <- commonmark::markdown_html(md, extensions = TRUE)

html <- paste0(
  '<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>CSE2DV Assessment 2 - Task 2A: Data Processing</title>',
  '<style>',
  'body{font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",Roboto,sans-serif;max-width:1050px;margin:2rem auto;padding:0 1.5rem;line-height:1.6;color:#2c3e50;background:#fff;}',
  'h1,h2,h3{color:#1b365d;margin-top:1.8rem;} h1{border-bottom:2px solid #18bc9c;padding-bottom:.4rem;}',
  '.meta{background:#f4f7f9;border-left:4px solid #18bc9c;padding:1rem 1.25rem;margin-bottom:2rem;border-radius:4px;}',
  'pre{background:#f8f9fa;border:1px solid #e1e4e8;border-radius:6px;padding:1rem;overflow-x:auto;font-size:.86rem;}',
  'code{font-family:Consolas,Monaco,monospace;background:#f1f3f5;padding:.1rem .3rem;border-radius:3px;font-size:.9em;}',
  'pre code{background:none;padding:0;}',
  'table{border-collapse:collapse;width:100%;margin:1.2rem 0;font-size:.88rem;}',
  'th,td{border:1px solid #dee2e6;padding:.45rem .65rem;text-align:left;}',
  'th{background:#2c3e50;color:#fff;} tr:nth-child(even){background:#f8f9fa;}',
  '</style></head><body>',
  '<div class="meta"><h1 style="margin-top:0;border:none;">CSE2DV Assessment 2 &mdash; Task 2A: Data Processing</h1>',
  '<strong>Public Transport Service Availability Across Greater Melbourne LGAs</strong><br>',
  'William Ekapanna Rusmana | Generated: ', format(Sys.Date(), "%d %B %Y"), '</div>',
  body, '</body></html>'
)

writeLines(html, "Task2A_Data_Processing.html", useBytes = TRUE)
unlink("Task2A_Data_Processing.md")
cat("Knitted Task2A_Data_Processing.html:", file.info("Task2A_Data_Processing.html")$size, "bytes\n")
