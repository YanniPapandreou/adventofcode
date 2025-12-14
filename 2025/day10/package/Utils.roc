module [sym_diff]

sym_diff : Set k, Set k -> Set k
sym_diff = |s1, s2|
    union = Set.union(s1, s2)
    intersection = Set.intersection(s1, s2)
    Set.difference(union, intersection)
