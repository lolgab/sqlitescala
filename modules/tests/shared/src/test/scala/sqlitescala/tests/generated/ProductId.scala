package sqlitescala.tests.generated

opaque type ProductId = Long

object ProductId:
  def apply(id: Long): ProductId = id
  extension (id: ProductId) def value: Long = id
