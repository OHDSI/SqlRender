library("testthat")

# sparkHandleInsert() looks up the columns of the target table using 'show columns in <table>'. This creates a
# connection that only supports that query, returning the given column names, so no Spark instance is needed.
setClass("StubSparkConnection", representation(jConnection = "jobjRef"))

createStubSparkConnection <- function(columnNames) {
  factory <- rJava::.jcall("javax/sql/rowset/RowSetProvider", "Ljavax/sql/rowset/RowSetFactory;", "newFactory")
  resultSet <- rJava::.jcall(factory, "Ljavax/sql/rowset/CachedRowSet;", "createCachedRowSet")
  metaData <- rJava::.jnew("javax/sql/rowset/RowSetMetaDataImpl")
  rJava::.jcall(metaData, "V", "setColumnCount", 1L)
  rJava::.jcall(metaData, "V", "setColumnName", 1L, "COL_NAME")
  rJava::.jcall(metaData, "V", "setColumnType", 1L, 12L) # java.sql.Types.VARCHAR
  rJava::.jcall(resultSet, "V", "setMetaData", rJava::.jcast(metaData, "javax/sql/RowSetMetaData"))
  for (columnName in columnNames) {
    rJava::.jcall(resultSet, "Z", "last")
    rJava::.jcall(resultSet, "V", "moveToInsertRow")
    rJava::.jcall(resultSet, "V", "updateString", 1L, columnName)
    rJava::.jcall(resultSet, "V", "insertRow")
    rJava::.jcall(resultSet, "V", "moveToCurrentRow")
  }
  rJava::.jcall(resultSet, "V", "beforeFirst")

  # Proxy implementing the interface, where calling the given method returns the given value:
  createProxy <- function(interface, method, returnValue) {
    target <- rJava::.jnew("java/util/concurrent/atomic/AtomicReference", rJava::.jcast(returnValue, "java/lang/Object"))
    rJava::.jcall(
      "java/beans/EventHandler",
      "Ljava/lang/Object;",
      "create",
      rJava::.jfindClass(interface),
      rJava::.jcast(target, "java/lang/Object"),
      "get",
      rJava::.jnull("java/lang/String"),
      method
    )
  }
  statement <- createProxy("java.sql.Statement", "executeQuery", resultSet)
  jConnection <- createProxy("java.sql.Connection", "createStatement", statement)
  return(new("StubSparkConnection", jConnection = jConnection))
}

normalizeSpaces <- function(sql) {
  return(gsub("\\s+", " ", trimws(sql)))
}

test_that("sparkHandleInsert keeps negative numbers in VALUES", {
  connection <- createStubSparkConnection(c("time_id", "start_day", "end_day"))
  sql <- sparkHandleInsert("INSERT INTO s.t (time_id, start_day, end_day) VALUES (1, -365, -365);", connection)
  expect_equal(normalizeSpaces(sql), "INSERT INTO s.t VALUES (1, -365, -365);")
})

test_that("sparkHandleInsert keeps all rows in VALUES", {
  connection <- createStubSparkConnection(c("time_id", "start_day", "end_day"))
  sql <- sparkHandleInsert(
    "INSERT INTO s.t(time_id, start_day, end_day) VALUES (1, -365, -365), \n(2, -364, -364);",
    connection
  )
  expect_equal(normalizeSpaces(sql), "INSERT INTO s.t VALUES (1, -365, -365), (2, -364, -364);")
})

test_that("sparkHandleInsert keeps expressions in VALUES", {
  connection <- createStubSparkConnection(c("a", "b", "c"))
  sql <- sparkHandleInsert("INSERT INTO s.t (a, b, c) VALUES (1, 'x, y', -2), (2, CAST(-1 AS INT), NULL);", connection)
  expect_equal(normalizeSpaces(sql), "INSERT INTO s.t VALUES (1, 'x, y', -2), (2, CAST(-1 AS INT), NULL);")
})

test_that("sparkHandleInsert fills missing columns in VALUES with NULL", {
  connection <- createStubSparkConnection(c("a", "b", "c"))
  sql <- sparkHandleInsert("INSERT INTO s.t (c, a) VALUES (-3, 1), (-4, 2);", connection)
  expect_equal(normalizeSpaces(sql), "INSERT INTO s.t VALUES (1, NULL, -3), (2, NULL, -4);")
})
