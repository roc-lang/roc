ZeroSizedListLargeConstant := {}

# A constant list of zero-sized items holds no allocation, so it may count
# more items than a U32 can, and storing it as a constant keeps that count.
big : List({})
big = match [{}].append_range_within(0, 4999999999) {
	Ok(list) => list
	Err(OutOfBounds) => crash "start was out of bounds"
}

expect big.len() == 5000000000
