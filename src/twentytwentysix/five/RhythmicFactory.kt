package twentytwentysix.five

import util.kotlin.Part
import util.kotlin.Read
import util.kotlin.runPart
import kotlin.text.digitToChar

fun main() {
    runPart(Part.ONE, { microwaveNumbersDepth3(Read.asString("twentytwentysix/five/input.txt")) })
    runPart(Part.TWO, { microwaveNumbersAll(Read.asString("twentytwentysix/five/input.txt")) })
}

private fun microwaveNumbersDepth3(input: String): Int =
    microwaveNumbers(
        setOf(0),
        input.split(" ").map(::parseButton),
        0,
        { _, d -> d <= 3 }
    ).sum()

private fun microwaveNumbersAll(input: String): Int =
    microwaveNumbers(
        setOf(0),
        input.split(" ").map(::parseButton),
        0,
        { v, _ -> v < 10_000 }
    ).sum()

private tailrec fun microwaveNumbers(
    current: Set<Int>,
    buttons: List<Button>,
    depth: Int,
    isAllowed: (Int, Int) -> Boolean,
    numbers: Set<Int> = emptySet(),
): Set<Int> {
    val new = current.filter { it !in numbers && isAllowed(it, depth) }

    return if (new.isEmpty()) {
        numbers
    } else {
        microwaveNumbers(
            new.flatMap { v -> buttons.map { it.press(v) } }.toSet(),
            buttons,
            depth + 1,
            isAllowed,
            numbers + new,
        )
    }
}

private fun parseButton(input: String): Button =
    when (val label = input.removeSurrounding("[", "]")) {
        "oct" -> Button.Octal
        "bksp" -> Button.Backspace
        else if '*' in label -> Button.Multiply(label.drop(1).toInt())
        else if '/' in label -> Button.Divide(label.drop(1).toInt())
        else if "->" in label -> Button.Replace(label[0].digitToInt(), label[3].digitToInt())
        else -> Button.Value(label.toInt())
    }

private sealed interface Button {
    data class Value(val value: Int) : Button
    data class Multiply(val factor: Int) : Button
    data class Divide(val divisor: Int): Button
    data class Replace(val from: Int, val to: Int) : Button
    data object Octal : Button
    data object Backspace : Button

    fun press(value: Int): Int =
        when (this) {
            is Value -> if (value == 0) this.value else value * 10 + this.value
            is Multiply -> value * this.factor
            is Divide -> value / this.divisor
            is Replace -> value.toString()
                .replace(this.from.digitToChar(), this.to.digitToChar())
                .toInt()
            is Octal -> value.toString(8).toInt()
            is Backspace -> value / 10
        }
}
