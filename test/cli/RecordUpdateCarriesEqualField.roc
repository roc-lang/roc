# The update's carried fields and the record it is compared with describe the
# same types separately, so neither side has anything to add to the other.
Meters :: F64.{
	is_eq : _

	from_f64 : F64 -> Meters
	from_f64 = |meters| Meters.(meters)

	zero : Meters
	zero = Meters.(0.0)
}

View :: [].{
	Ground : { right : Meters, forward : Meters }

	Point : { right : Meters, forward : Meters, height : Meters }

	PointAhead :: View.Point.{
		to_point : View.PointAhead -> View.Point
		to_point = |View.PointAhead.(point)| point
	}

	GroundAhead :: View.Ground.{
		at_height : View.GroundAhead, Meters -> View.PointAhead
		at_height = |View.GroundAhead.(point), height|
			View.PointAhead.({ right: point.right, forward: point.forward, height })
	}

	ahead : View.Ground -> Try(View.GroundAhead, [Behind])
	ahead = |point| if (point.forward == Meters.zero) Err(Behind) else Ok(View.GroundAhead.(point))
}

sample : View.Point
sample = { right: Meters.from_f64(1.0), forward: Meters.from_f64(5.0), height: Meters.from_f64(2.0) }

expect
	match View.ahead({ right: sample.right, forward: sample.forward }) {
		Ok(point) =>
			[Meters.from_f64(3.0), Meters.zero].all(
				|height| point.at_height(height).to_point() == { ..sample, height },
			)
		Err(Behind) => Bool.False
	}
