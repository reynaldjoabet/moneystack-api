package moneystack.model.budget

final case class FlowLink(source: String, target: String, valueMinor: Long) derives CanEqual
