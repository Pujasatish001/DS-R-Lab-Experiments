library(mongolite)

# Connect to MongoDB
col <- mongo("students", "college")

# Insert 5 JSON documents
col$insert(c(
  '{"name":"Arun","dept":"CSE","marks":85,"skills":["R","Python"]}',
  '{"name":"Priya","dept":"CSE","marks":90,"skills":["R"]}',
  '{"name":"Rahul","dept":"IT","marks":75,"skills":["Java"]}',
  '{"name":"Divya","dept":"IT","marks":60,"skills":["R"]}',
  '{"name":"Kumar","dept":"CSE","marks":35}'
))

# Insert from data frame
col$insert(data.frame(name="Ravi", dept="IT", marks=80))

cat("\n===== TOTAL DOCUMENTS =====\n")
print(col$count())

cat("\n===== STUDENT RECORDS =====\n")
print(col$find())

# Retrieve documents with condition and sorting
cat("\n===== STUDENTS WITH MARKS ABOVE 70 =====\n")
print(col$find('{"marks":{"$gt":70}}',
               fields='{"_id":0,"name":1,"marks":1}',
               sort='{"marks":-1}'))

# Count students knowing R
cat("\n===== STUDENTS KNOWING R =====\n")
print(col$count('{"skills":"R"}'))

# Update student marks
col$update('{"name":"Divya"}',
           '{"$set":{"marks":40}}')

cat("\n===== UPDATED STUDENT =====\n")
print(col$find('{"name":"Divya"}'))

# Department-wise average
cat("\n===== DEPARTMENT-WISE AVERAGE =====\n")
print(col$aggregate('[{"$group":{"_id":"$dept",
                       "average":{"$avg":"$marks"}}}]'))

# Delete students with marks below 45
col$remove('{"marks":{"$lt":45}}')

cat("\n===== REMAINING DOCUMENTS =====\n")
print(col$count())

# Convert into data frame
df <- col$find()

cat("\n===== FINAL STUDENT DATA =====\n")
print(df)

cat("\n===== AVERAGE MARKS =====\n")
print(mean(df$marks))