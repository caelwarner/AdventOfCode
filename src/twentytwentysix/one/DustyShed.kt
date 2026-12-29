package twentytwentysix.one

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.runPart

fun main() {
    runPart(Part.ONE) { threeMostCommonIds(Read.asStringList("twentytwentysix/one/input.txt")) }
    runPart(Part.TWO) { threeLeastCommonIds(Read.asStringList("twentytwentysix/one/input.txt")) }
}

private fun threeMostCommonIds(input: List<String>): Int =
    frequencyList(input)
        .takeLast(3)
        .reduce(Int::times)

private fun threeLeastCommonIds(input: List<String>): Int =
    frequencyList(input)
        .take(3)
        .reduce(Int::times)

private fun frequencyList(input: List<String>): List<Int> =
    input.map { it.toInt() }
        .groupingBy { it }
        .eachCount()
        .entries
        .sortedBy { it.value }
        .map { it.key }