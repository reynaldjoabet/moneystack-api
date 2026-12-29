package moneystack.model.budget

final case class BankConnectionView(
    bankConnection: BankConnection,
    accounts: List[ConnectedBankAccount]
)
