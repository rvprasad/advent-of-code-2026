import java.io.File
import kotlin.math.ceil
import kotlin.math.sqrt

fun readInput(filename: String) =
    Regex("Seed: (\\w+)\nPassword start: (\\d+)\nPassword length: (\\d+)")
        .findAll(File(filename).readText())
        .first()
        .groupValues
        .drop(1)
        .toList()
        .let {
            Triple(it[0], it[1].toLong(), it[2].toInt())
        }

fun performNSteps(seed: String, n: Int) =
    (0..n).fold(seed) { s, i ->
        s + s.substring(i, i + i + 1).reversed()
    }

fun getStepAt(start: Long, seedLen: Int) =
    // solve for n in (n * (n + 1)) / 2 = sum of numbers
    ceil((sqrt((1 + 4 * (2 * (start - seedLen))).toDouble()) - 1) / 2).toInt()

fun getStepStart(step: Int, seedLen: Int) = (seedLen + (step * (step - 1)) / 2).toLong()

fun solve(seed: String, pStart: Long, pLen: Int): String {
    if (pStart + pLen < (10 + seed.count())) {
        val start = pStart - 1
        return performNSteps(seed, 4).substring(start.toInt(), start.toInt() + pLen)
    } else {
        val seedLen = seed.count()
        val steps = getStepAt(pStart, seedLen)..getStepAt(pStart + pLen, seedLen)
        val stepStrings = steps.map { solve(seed, it.toLong(), it) }
        val span = stepStrings.joinToString("") { it.reversed() }
        val startInSpan = pStart - getStepStart(steps.first(), seedLen) - 1
        return span.substring(startInSpan.toInt(), startInSpan.toInt() + pLen)
    }
}

val [seed, start, len] = readInput(args[0])
println(solve(seed, start, len))
println(solve(seed, start + 100000000000000, len))
