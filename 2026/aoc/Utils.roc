Utils :: [].{
	get_counts_dict : List(a) -> Dict(a, U64) where [a.to_hash : _, a.is_eq : _]
	get_counts_dict = |items| {
		items.fold(
			Dict.empty(),
			|cnts, item| cnts.update(
				item,
				|entry| Ok(entry.ok_or(0) + 1),
			),
		)
	}
}
