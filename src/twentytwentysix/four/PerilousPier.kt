package twentytwentysix.four

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.runPart

fun main() {
    runPart(Part.ONE, { sumMinInstructionLength(Read.asStringList("twentytwentysix/four/input.txt")) })
    runPart(Part.TWO, { combinedMinInstructionLength(Read.asStringList("twentytwentysix/four/input.txt")) })
}

private fun sumMinInstructionLength(input: List<String>): Int =
    input.sumOf(::minInstructionLength)

private fun combinedMinInstructionLength(input: List<String>): Int =
    minInstructionLength(input.joinToString(""))

private fun minInstructionLength(barcode: String): Int =
    (1..barcode.length).first { canPrint(barcode, it) }

private fun canPrint(barcode: String, length: Int): Boolean =
    (0..<length)
        .all { offset ->
            barcode
                .slice(offset..<barcode.length step length)
                .toSet()
                .filter { it != '?' }
                .size <= 1
        }

