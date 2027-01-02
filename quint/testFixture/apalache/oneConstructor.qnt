// Values of a sum type with one constructor: picked from a set, put in a nested
// record, and compared with a record's field (#1492, #2002, #2021)
module oneConstructor {
  type Id = MkId(int)

  pure val ids: Set[Id] = Set(MkId(1), MkId(2))
  pure val one: Id = MkId(1)

  var seen: Set[Id]
  var last: { inner: { id: Id }, flag: bool }

  action init = all {
    seen' = Set(),
    last' = { inner: { id: one }, flag: true },
  }

  action add(id: Id): bool = all {
    seen' = seen.union(Set(id)),
    last' = { ...last, inner: { id: MkId(2) } },
  }

  action step = {
    nondet picked: Id = ids.oneOf()
    add(picked)
  }

  val inv = and {
    seen.subseteq(ids),
    { id: one }.id == one,
  }
}

// The comparison alone: with a state variable of such a type, it did not fail (#2022)
module oneConstructorEq {
  type Id = MkId(int)

  pure val one: Id = MkId(1)

  var n: int

  action init = n' = 0
  action step = n' = n

  val inv = one == one
}
