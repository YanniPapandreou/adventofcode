module []

Row : List I64
Col : List I64
Matrix : List Row
Dims : { nrow : U64, ncol : U64 }

nrows : Matrix -> U64
nrows = |mat| List.len(mat)

ncols : Matrix -> U64
ncols = |mat|
    when mat is
        [] -> 0
        [[]] -> 0
        [row, ..] -> List.len(row)

dims : Matrix -> Dims
dims = |mat| { nrow: nrows(mat), ncol: ncols(mat) }

row_to_str : Row -> Str
row_to_str = |row| row |> List.map(Num.to_str) |> Str.join_with(" ")

matrix_to_str : Matrix -> Str
matrix_to_str = |mat|
    mat |> List.map(row_to_str) |> Str.join_with("\n")

get_entry : Matrix, U64, U64 -> I64
get_entry = |mat, i, j|
    row =
        when List.get(mat, i) is
            Ok r -> r
            Err OutOfBounds -> crash "get_entry: row index out of bounds"
    when List.get(row, j) is
        Ok v -> v
        Err OutOfBounds -> crash "get_entry: column index out of bounds"

get_row : Matrix, U64 -> Row
get_row = |mat, i|
    when List.get(mat, i) is
        Ok row -> row
        Err OutOfBounds -> crash "get_row: row index ${Num.to_str(i)} out of bounds for mat:\n${matrix_to_str(mat)}"

get_col : Matrix, U64 -> Col
get_col = |mat, j|
    { nrow, ncol: _ } = dims(mat)
    List.range({ start: At 0, end: Before nrow })
    |> List.walk([], |state, i| List.append(state, get_entry(mat, i, j)))

expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_col(mat, 0)
    func_out == [1, 4, 7]
expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_col(mat, 1)
    func_out == [2, 5, 8]
expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_col(mat, 2)
    func_out == [3, 6, 9]
expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_row(mat, 0)
    func_out == [1, 2, 3]
expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_row(mat, 1)
    func_out == [4, 5, 6]
expect
    mat = [[1, 2, 3], [4, 5, 6], [7, 8, 9]]
    func_out = get_row(mat, 2)
    func_out == [7, 8, 9]

find_pivot_row : Matrix, U64 -> Result U64 [EmptyMatrix, AllZeroColumn, ColumnWasEmpty]
find_pivot_row = |mat, j|
    when mat is
        [] -> Err EmptyMatrix
        [[]] -> Err EmptyMatrix
        _ ->
            col = get_col(mat, j)
            pivot_row =
                col
                |> List.map_with_index(|v, i| (i, v))
                |> List.sort_with(
                    |(_i1, v1), (_i2, v2)|
                        Num.compare(Num.abs(v1), Num.abs(v2)),
                )
                |> List.last
            when pivot_row is
                Ok (_i, v) if v == 0 -> Err AllZeroColumn
                Ok (i, _v) -> Ok i
                Err ListWasEmpty -> Err ColumnWasEmpty

expect
    mat = [[1, -2, 3], [4, 5, 6], [7, -8, 9]]
    func_out = find_pivot_row(mat, 1)
    func_out == Ok 2
expect
    mat = [[1, 2, 3], [4, -1, 6], [7, -8, 9]]
    func_out = find_pivot_row(mat, 1)
    func_out == Ok 2
expect
    mat = [[1, 0, 1], [1, 0, 1], [1, 0, 1]]
    func_out = find_pivot_row(mat, 1)
    func_out == Err AllZeroColumn
expect
    mat = []
    func_out = find_pivot_row(mat, 1)
    func_out == Err EmptyMatrix
expect
    mat = [[]]
    func_out = find_pivot_row(mat, 1)
    func_out == Err EmptyMatrix

swap_rows : Matrix, U64, U64 -> Matrix
swap_rows = |mat, i1, i2|
    row1 = get_row(mat, i1)
    row2 = get_row(mat, i2)
    mat
    |> List.set(i1, row2)
    |> List.set(i2, row1)

expect
    mat = [[1, 2, 3, 4], [5, 6, 7, 8], [9, 10, 11, 12]]
    func_out = swap_rows(mat, 0, 2)
    func_out == [[9, 10, 11, 12], [5, 6, 7, 8], [1, 2, 3, 4]]

add_multiple_of_row : Matrix, U64, U64, I64 -> Matrix
add_multiple_of_row = |mat, i1, i2, factor|
    row1 = get_row(mat, i1)
    row2 = get_row(mat, i2)
    new_row_1 = List.map2(row1, row2, |v1, v2| v1 + factor * v2)
    mat |> List.set(i1, new_row_1)

expect
    mat = [[1, 2, 3, 4], [5, 6, 7, 8], [9, 10, 11, 12]]
    func_out = add_multiple_of_row(mat, 1, 0, -5)
    func_out == [[1, 2, 3, 4], [0, -4, -8, -12], [9, 10, 11, 12]]

swap_entries : Col, U64, U64 -> Col
swap_entries = |col, i1, i2|
    v1 =
        when List.get(col, i1) is
            Ok v -> v
            Err OutOfBounds -> crash "swap_entry: index out of bounds"
    v2 =
        when List.get(col, i2) is
            Ok v -> v
            Err OutOfBounds -> crash "swap_entry: index out of bounds"
    col |> List.set(i1, v2) |> List.set(i2, v1)

expect
    col = [1, 2, 3, 4]
    func_out = swap_entries(col, 0, 2)
    func_out == [3, 2, 1, 4]

add_multiple_of_entry : Col, U64, U64, I64 -> Col
add_multiple_of_entry = |col, i1, i2, factor|
    v1 =
        when List.get(col, i1) is
            Ok v -> v
            Err OutOfBounds -> crash "add_multiple_of_entry: index out of bounds"
    v2 =
        when List.get(col, i2) is
            Ok v -> v
            Err OutOfBounds -> crash "add_multiple_of_entry: index out of bounds"
    new_v1 = v1 + factor * v2
    col |> List.set(i1, new_v1)

expect
    col = [1, 2, 3, 4]
    func_out = add_multiple_of_entry(col, 1, 0, -2)
    func_out == [1, 0, 3, 4]

gaussian_elimination : Matrix -> Result Matrix _
gaussian_elimination = |mat|
    { nrow, ncol } = dims(mat)
    List.range({ start: At 0, end: Before Num.min(ncol, nrow) })
    |> List.walk(
        Ok mat,
        |state, j|
            when state is
                Err _ -> crash "this should not happen"
                Ok mat_acc ->
                    pivot_res = find_pivot_row(mat_acc, j)
                    when pivot_res is
                        Err EmptyMatrix -> crash "gaussian_elimination: empty matrix"
                        Err ColumnWasEmpty -> crash "gaussian_elimination: column was empty"
                        Err AllZeroColumn -> state
                        Ok pivot_row ->
                            mat1 = if pivot_row != j then swap_rows(mat_acc, j, pivot_row) else mat_acc
                            List.range({ start: At 0, end: Before nrow })
                            |> List.walk(
                                mat1,
                                |acc, i|
                                    when i is
                                        v if v == j -> acc
                                        _ ->
                                            entry_ij = get_entry(acc, i, j)
                                            if entry_ij != 0 then
                                                add_multiple_of_row(acc, i, j, -(entry_ij // get_entry(acc, j, j)))
                                            else
                                                acc,
                            )
                            |> Ok,
    )

expect
    mat = [
        [0, 0, 0, 0, 1, 1, 3],
        [0, 1, 0, 0, 0, 1, 5],
        [0, 0, 1, 1, 1, 0, 4],
        [1, 1, 0, 1, 0, 0, 7],
    ]
    func_out = gaussian_elimination(mat)
    func_out
    == Ok
        (
            [
                [1, 0, 0, 1, 0, -1, 2],
                [0, 1, 0, 0, 0, 1, 5],
                [0, 0, 1, 1, 0, -1, 1],
                [0, 0, 0, 0, 1, 1, 3],
            ]
        )

