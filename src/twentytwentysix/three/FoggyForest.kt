package twentytwentysix.three

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.findAllChars
import util.kotlin.runPart

fun main() {
    runPart(Part.ONE, { countSquareTreePatterns(Read.asStringList("twentytwentysix/three/input.txt"), { it == 0 }) })
    runPart(Part.TWO, { countSquareTreePatterns(Read.asStringList("twentytwentysix/three/input.txt"), { true }) })
}

private fun countSquareTreePatterns(input: List<String>, pred: (Int) -> Boolean): Int {
    val trees = input.findAllChars('#').toSet()

    return trees.sumOf { tree ->
        (1..<input[0].length).sumOf { size ->
            (0..<size)
                .filter(pred)
                .count {
                    trees.containsAll(listOf(
                        tree.right(size - it).down(it),
                        tree.down(size - it).left(it),
                        tree.right(size - it * 2).down(size)
                    ))
                }
        }
    }
}