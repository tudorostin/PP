import scala.language.implicitConversions

trait FilterCond {
  def eval(r: Row): Option[Boolean]

  // TODO 2.2
  def ===(other: FilterCond): FilterCond = {
    Compound(_==_, List(this, other))
  }
  def &&(other: FilterCond): FilterCond = {
    Compound(_&&_, List(this, other))
  }
  def ||(other: FilterCond): FilterCond = {
    Compound(_||_, List(this, other))
  }
  def unary_! : FilterCond = {
    Not(this)
  }
}

case class Field(colName: String, predicate: String => Boolean) extends FilterCond {
  override def eval(r: Row): Option[Boolean] =  {
    //aflu valoarea din coloana, apoi aplic predicate pe acea valoare
      r.get(colName).map(predicate)
  }
}

case class Compound(op: (Boolean, Boolean) => Boolean, conditions: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    //flatMap realizeaza noua lista dupa evaluare, apoi fac SI pe toate elementele rezultand valoarea
    Some(conditions.flatMap(_.eval(r)).reduce(op))
  }
}

case class Not(f: FilterCond) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = f.eval(r).map(x => !x)
}

def And(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 && f2
}
def Or(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 || f2
}
def Equal(f1: FilterCond, f2: FilterCond): FilterCond = {
  f1 === f2
}

case class Any(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    // operatia OR pe lista
    Some(fs.flatMap(_.eval(r)).reduce(_||_))
  }
}

case class All(fs: List[FilterCond]) extends FilterCond {
  override def eval(r: Row): Option[Boolean] = {
    // operatia AND pe lista
    Some(fs.flatMap(_.eval(r)).reduce(_&&_))
  }
}