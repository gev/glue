# Lists and strings

Import `list` for ordered sequences. String positions use Unicode code points. Length, head, last, position, find, take, drop, tail, but-last, append, prepend, sort, reverse, partition, filter, map, folds, zip and zip-with accept strings. Filter and slicing return strings, partition returns a list of two strings, and map and zip return lists. Zip stops at the shorter input. Flatten operates on lists.

`(concat left right)` joins two strings or two lists. Void acts as an identity on either side. Convert numeric text explicitly in the calling application. Use data.merge for keyed data. `(insert index value sequence)` inserts a substring or a single list element. Valid indices run from zero through length inclusive. Invalid indices produce an evaluation error.

`range` excludes its stop. A step directed away from the stop yields an empty list. A zero step raises an error. Foldl visits left to right with accumulator first. Foldr visits right to left with element first.
