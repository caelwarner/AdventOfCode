package twentytwentysix.six

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.Vec2
import util.kotlin.runPart

fun main() {
    runPart(Part.ONE, { findCenterOfGrid(Read.asStringList("twentytwentysix/six/input.txt")) })
    runPart(Part.TWO, { findCoordinates(Read.asStringList("twentytwentysix/six/input.txt")) })
}

private fun findCenterOfGrid(input: List<String>): Int =
    erodeCorners(input.flatMap(::parseLightConnection))

private fun findCoordinates(input: List<String>): Vec2 =
    trilateration(input.flatMap(::parseLightConnection))

private fun trilateration(lightConnections: List<Pair<Int, Int>>): Vec2 {
    val positions = (0..100).flatMap { x -> (0..100).map { y -> Vec2(x, y) } }

    fun findMatches(points: List<Pair<Vec2, Map<Int, Int>>>, to: Int): List<Vec2> =
            positions.filter { p -> points.all { it.first.manhattanDist(p) == it.second.getValue(to) } }

    val distancesFrom = distances(lightConnections, setOf(2026), 0, emptyMap())
    val refPoints = listOf(
        Vec2(47, 30) to distances(lightConnections, setOf(1), 0, emptyMap()),
        Vec2(29, 59) to distances(lightConnections, setOf(2), 0, emptyMap()),
        Vec2(56, 35) to distances(lightConnections, setOf(3), 0, emptyMap()),
    )

    val points = refPoints + lightConnections
        .map { it.second to findMatches(refPoints, it.second) }
        .filter { it.second.count() == 1 }
        .map { it.second.first() to mapOf(2026 to distancesFrom.getValue(it.first)) }

    return findMatches(points, 2026).single()
}

private tailrec fun distances(
    lightConnections: List<Pair<Int, Int>>,
    frontier: Set<Int>,
    distance: Int,
    known: Map<Int, Int>,
): Map<Int, Int> =
    if (frontier.isEmpty()) known
    else distances(
        lightConnections,
        frontier
            .flatMap { light ->
                lightConnections
                    .filter { light == it.first || light == it.second }
                    .flatMap { it.toList() }
            }
            .filterNot { it in known || it in frontier }
            .toSet(),
        distance + 1,
        known + frontier.associateWith { distance },
    )

private tailrec fun erodeCorners(lightConnections: List<Pair<Int, Int>>): Int {
    val counts = lightConnections
        .flatMap { it.toList() }
        .groupingBy { it }
        .eachCount()

    if (lightConnections.count() <= 4) {
        return counts.maxBy { it.value }.key
    }

    return erodeCorners(lightConnections.filter {
        counts.getValue(it.first) > 2 && counts.getValue(it.second) > 2
    })
}

private fun parseLightConnection(input: String): List<Pair<Int, Int>> =
    input
        .substringAfter("-")
        .split(",")
        .map { (input.substringBefore('-').toInt() to it.toInt()) }
