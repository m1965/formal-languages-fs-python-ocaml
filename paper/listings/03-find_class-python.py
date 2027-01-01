def find_equivalence_class(p: State, Partition: set[SetState[State]]) -> SetState[State]:
    return arb({ C for C in Partition if p in C })
