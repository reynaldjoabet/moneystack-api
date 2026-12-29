package moneystack.model.portfolio

import moneystack.model.KeyedEnum

enum VehicleClass(val key: String, val curve: List[Int]) derives CanEqual {

  case Sedan      extends VehicleClass("sedan", List(20, 15, 12, 10, 8, 7, 6, 5, 5, 4))
  case Suv        extends VehicleClass("suv", List(18, 14, 11, 10, 8, 7, 6, 5, 5, 4))
  case Truck      extends VehicleClass("truck", List(15, 12, 10, 9, 8, 7, 6, 5, 5, 4))
  case Luxury     extends VehicleClass("luxury", List(25, 18, 14, 12, 10, 8, 7, 6, 5, 5))
  case Ev         extends VehicleClass("ev", List(22, 17, 13, 10, 8, 7, 6, 5, 5, 4))
  case Motorcycle extends VehicleClass("motorcycle", List(20, 15, 12, 10, 8, 7, 6, 5, 5, 4))
  case OtherClass extends VehicleClass("other", List(20, 15, 12, 10, 8, 7, 6, 5, 5, 4))

}

object VehicleClass extends KeyedEnum[VehicleClass] { def key(a: VehicleClass) = a.key }
