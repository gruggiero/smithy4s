$version: "2.0"

namespace smithy4s.example

use smithy4s.meta#derivedFrom

structure DerivedSource {
    @required
    orderId: String
    @required
    customerName: String
    @required
    status: String
}

// Tier 1: Simple field selection
@derivedFrom([{
    source: DerivedSource,
    mappings: {
        orderId: "orderId",
        customerName: "customerName"
    }
}])
structure DerivedOrderSummaryBase {
    @required
    orderId: String
    @required
    customerName: String
}

// Tier 1: Field renaming
@derivedFrom([{
    source: DerivedSource,
    mappings: {
        id: "orderId",
        name: "customerName"
    }
}])
structure DerivedRenamed {
    @required
    id: String
    @required
    name: String
}

// Tier 1: Extra required params
@derivedFrom([{
    source: DerivedSource,
    mappings: {
        orderId: "orderId"
    }
}])
structure DerivedWithExtra {
    @required
    orderId: String
    @required
    rating: Integer
}

// Multi-source derivation
structure DerivedCustomerInfo {
    @required
    email: String
}

@derivedFrom([
    {
        source: DerivedSource,
        as: "order",
        mappings: {
            id: "orderId"
        }
    },
    {
        source: DerivedCustomerInfo,
        as: "customer",
        mappings: {
            email: "email"
        }
    }
])
structure DerivedMultiSource {
    @required
    id: String
    @required
    email: String
}

// Optional member chain
structure DerivedAddress {
    @required
    city: String
}

structure DerivedPerson {
    @required
    name: String
    address: DerivedAddress
}

@derivedFrom([{
    source: DerivedPerson,
    mappings: {
        city: "address.city"
    }
}])
structure DerivedPersonCity {
    city: String
}

// Tier 4/5/6: Filters, functions, pipes
structure DerivedItem {
    @required
    name: String
    @required
    price: Integer
    @required
    active: Boolean
}

list DerivedItemList {
    member: DerivedItem
}

structure DerivedOrder {
    @required
    items: DerivedItemList
}

structure DerivedOrderExpressionsSummary {
    @required
    activeNames: DerivedStringList
    @required
    itemCount: Integer
    firstActiveName: String
}

list DerivedStringList {
    member: String
}

@derivedFrom([{
    source: DerivedOrder,
    mappings: {
        activeNames: "items[?active][*].name",
        itemCount: "length(items)",
        firstActiveName: "items[?active][*].name | [0]"
    }
}])
structure DerivedOrderExpressionsSummaryFromExpressions {
    @required
    activeNames: DerivedStringList
    @required
    itemCount: Integer
    firstActiveName: String
}
