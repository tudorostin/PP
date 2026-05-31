case class Database(tables: List[Table]) {
  // TODO 3.0
  override def toString: String = tables.map(t => t.tableName).mkString

  // TODO 3.1
  def insert(tableName: String): Database = {
    if(!tables.exists(t => t.tableName == tableName)) {
      Database(tables :+ Table(tableName, Nil))
    } else {
      this
    }
  }

  // TODO 3.2
  def update(tableName: String, newTable: Table): Database = {
    Database(tables.map(t => if (t.tableName != tableName) t else Table(tableName, newTable.tableData)))
  }
  
  // TODO 3.3
  def delete(tableName: String): Database = {
    Database(tables.filterNot(_.tableName == tableName))
  }

  // TODO 3.4
  def selectTables(tableNames: List[String]): Option[Database] = {
    val result = tables.filter(table => tableNames.contains(table.tableName))
    if(result.length == tableNames.length) {
      Some(Database(result))
    } else {
      None
    }
  }

  // TODO 3.5
  // Implement indexing here
  def apply(index: Int): Table = tables(index)

}
