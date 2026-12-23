import Meters
import Seconds

# Each module stores a closure capturing its own nominal type. The two type
# tables hold the same words, so only the module each one belongs to says
# which type a restored closure reads its capture at.
meters = Meters.saved({})
seconds = Seconds.saved({})

expect meters({}) == "Meters(7)"
expect seconds({}) == "Seconds(7)"
