
type Row = Map[String, String]
type Tabular = List[Row]

case class Table (tableName: String, tableData: Tabular) {
  
  // TODO 1.0
  //formez lista de chei
  def header: List[String] = {
    tableData.headOption.map(_.keys.toList).get
  }
  def data: Tabular = tableData
  def name: String = tableName


  // TODO 1.1
  override def toString: String = {
    //linia de chei
    val headerRow = header.mkString(",")
    //pentru fiecare rand iau valorile din cheia respectiva si formez randul
    val rows = data.map { row =>
      header.map(col => row.get(col).mkString(" ")).mkString(",")
    }
    //afisez atat cheile, cat si randurile formate anterior
    (headerRow +: rows).mkString("\n")
  }

  // TODO 1.3
    def insert(row: Row): Table = {
      if (header.sorted == row.keys.toList.sorted) {
        //daca nu exista cheia respectiva, adaug randul
        if (!tableData.exists(r => r.get("id") == row.get("id")))
           Table("insert", tableData :+ row)
        else
          this // deja există cheia respectiva => nu adaugam randul
      } else {
        this // header incompatibil
      }
    }


  // TODO 1.4
  def delete(row: Row): Table = {
    //selectez randurile care NU sunt egale cu randul primit
    Table("delete unwanted rows", tableData.filterNot(x => x == row))
  }

  // TODO 1.5
  def sort(column: String, ascending: Boolean = true): Table = {
     if(ascending) {
       //sortare crescatoare
        Table("sort ascending", tableData.sortBy(col => col(column)))
    } else {
       //sortare descrescatoare
        Table("sort not ascending", tableData.sortBy(col => col(column)).reverse)
    }
  }

  // TODO 1.6
  def select(columns: List[String]): Table = {
    //pentru fiecare rand, pastrez cheile respective
    Table("select", tableData.map {
      row => row.filter {
        case (key, _) => columns.contains(key)
      }
    })
  }

  // TODO 1.7
  // Construiti headerele noi concatenand numele tabelei la headere
  def cartesianProduct(otherTable: Table): Table = ???
  
  // TODO 1.8
  def join(other: Table)(col1: String, col2: String): Table = ???

  // TODO 2.3
  def filter(f: FilterCond): Table = {
    //aplic filtru pe fiecare rand
    Table("filter", tableData.filter(row => f.eval(row).get))
  }
  
  // TODO 2.4
  def update(f: FilterCond, updates: Map[String, String]): Table = {
    //evaluez fiecare rand, iar daca este Some(true) suprascriu cu updates
    val modifiedRows = tableData.map {
      row => f.eval(row) match {
        case Some(true) => row ++ updates
    //altfel nu modific nimic
        case _ => row
      }
    }
    Table("update", modifiedRows)
  }

  // TODO 3.5
  // Implement indexing
  def apply(index: Int): Row = tableData(index)
}

object Table {
  // TODO 1.2
  def fromCSV(csv: String): Table = {
    //cream liniile
    val lines = csv.split("\n").toList
    //extragem cheile (sunt prima linie, separate prin virgula)
    val keys = lines.head.split(",").toList
    //restul sunt date de tabel => parcurg liniile fara head(keys)
    //apoi fac lista de valori, fac perechi(key, value) si le
    //transform in map
    val rows = lines.tail.map { line =>
      val values = line.split(",").toList
      keys.zip(values).toMap
    }
    //returnez map ul
    Table("fromCSV", rows)
  }

  // TODO 1.9
  def apply(name: String, s: String): Table = {
    Table(name, fromCSV(s).tableData)
  }
}