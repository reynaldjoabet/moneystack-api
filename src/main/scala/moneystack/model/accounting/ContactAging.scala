package moneystack.model.accounting

import moneystack.model.Title

final case class ContactAging(contactId: ContactId, name: Title, buckets: AgingBuckets)
