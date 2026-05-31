object Queries {
  def query_1(db: Database, ageLimit: Int, cities: List[String]): Option[Table] = {
//        val findTable = db.tables.find(_.tableName == "Customers")
//        findTable match {
//          case Some(orders) => val details = orders.tableData.filter {
//            row =>
//              val age = row.get("age").map(_.toInt).get
//              val city = row.get("city")
//              age > ageLimit && cities.contains(city)
//          }
//            val sorted = details.sortBy(id => id.get("id").map(_.toInt).get)
//            Some(Table("query2", sorted))
//          case _ => None
//        }
    Some(Table("query1", db.tables.find(_.tableName == "Customers")
                                .map(details => details.tableData
                                .filter(row => row.get("age").map(_.toInt).get > ageLimit
                                && cities.contains(row("city")))
                                .sortBy(id => id("id"))).get))
  }

  def query_2(db: Database, date: String, employeeID: Int): Option[Table] = {
//    val findTable = db.tables.find(_.tableName == "Orders")
//    findTable match {
//      case Some(orders) => val details = orders.tableData.filter {
//        row =>
//          val orderDate = row.get("date")
//          val employee_id = row.get("employee_id").map(_.toInt).get
//          orderDate.exists(_ > date) && (employee_id != employeeID)
//      }
//        val resultedMap = details.map(row => Map("order_id" -> row("order_id"), "cost" -> row("cost")))
//        val sorted = resultedMap.sortBy(cost => cost("cost")).reverse
//        Some(Table("query2", sorted))
//      case _ => None
//    }
    Some(Table("query2", db.tables.find(_.tableName == "Orders")
                                  .map(details => details.tableData
                                  .filter(row => row.get("date").exists(x => x > date)
                                  && row.get("employee_id").map(_.toInt).get != employeeID)
                                  .map(row => Map("order_id" -> row("order_id"), "cost" -> row("cost")))
                                  .sortBy(cost => cost("cost")).reverse).get))
  }

  def query_3(db: Database, minCost: Int): Option[Table] = {
    //    val ordersTable = db.tables.find(_.tableName == "Orders")
    //    ordersTable match {
    //      case Some(orders) => val details = orders.tableData.filter {
    //        row => val orderCost = row.get("cost").map(_.toInt).get
    //          orderCost > minCost
    //      }
    //      val resultedMap = details.map(row => Map("order_id" -> row("order_id"), "employee_id" -> row("employee_id"), "cost" -> row("cost")))
    //      val sorted = resultedMap.sortBy(employeeId => employeeId("employee_id"))
    //      Some(Table("query3", sorted))
    //      case _ => None
    //    }
    Some(Table("query3", db.tables.find(_.tableName == "Orders")
                                  .map(details => details.tableData
                                  .filter(row => row.get("cost").map(_.toInt).get > minCost)
                                  .map(row => Map("order_id" -> row("order_id"), "employee_id" -> row("employee_id"), "cost" -> row("cost")))
                                  .sortBy(employeeId => employeeId("employee_id"))).get))
  }
}
