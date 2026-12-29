package twentytwentysix.two

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.runPart

fun main() {
    runPart(Part.ONE) { pathDistance(Read.asString("twentytwentysix/two/input.txt")) }
    runPart(Part.TWO) { maxPathDistance(Read.asString("twentytwentysix/two/input.txt")) }
}

val positions = "roygbv"
    .withIndex()
    .associate { (i, c) -> c to i }

private fun pathDistance(input: String): Int =
    input.fold(0 to 0) { (acc, pos), instruction ->
        val next = positions.get(instruction)!!
        (acc + (if (next <= pos) next - pos + 6 else next - pos) to next)
    }
        .first

private fun maxPathDistance(input: String): Int =
    input.length * 6 - input.map { positions.getValue(it) }.max()