package util.kotlin

import kotlin.math.absoluteValue

data class Vec2(val x: Int, val y: Int) {
    operator fun plus(other: Vec2) = Vec2(x + other.x, y + other.y)
    operator fun minus(other: Vec2) = Vec2(x - other.x, y - other.y)
    operator fun times(scalar: Int) = Vec2(x * scalar, y * scalar)
    operator fun div(scalar: Int) = Vec2(x / scalar, y / scalar)
    
    fun down(): Vec2 = Vec2(x, y + 1)
    fun up(): Vec2 = Vec2(x, y - 1)
    fun left(): Vec2 = Vec2(x - 1, y)
    fun right(): Vec2 = Vec2(x + 1, y)

    fun down(n: Int) = Vec2(x, y + n)
    fun up(n: Int) = Vec2(x, y - n)
    fun left(n: Int) = Vec2(x - n, y)
    fun right(n: Int) = Vec2(x + n, y)

    fun manhattanDist(other: Vec2): Int =
        (this.x - other.x).absoluteValue + (this.y - other.y).absoluteValue

    override fun toString(): String =
        "$x,$y"
}