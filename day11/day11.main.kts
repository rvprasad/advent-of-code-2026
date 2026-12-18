import java.io.File
import kotlin.math.max
import kotlin.math.min

typealias Interval = Pair<Long, Long>

data class Instruction(val op: String, val opd1: Long, val cop: String, val copd: Long)

fun readProgram(filename: String) =
    Regex("acc = (\\S+) ([+-]) (\\S+)(?: if acc ([<>]) ([-\\d]+))?").let { regex ->
        File(filename)
            .readLines()
            .map {
                regex
                    .find(it.trim())!!
                    .groupValues
                    .drop(1)
            }.map {
                Instruction(
                    it[1],
                    (if (it[1] == "+") it[2] else it[0]).toLong(),
                    it[3],
                    it[4].let { if (it.isNotEmpty()) it.toLong() else 0 },
                )
            }
    }

fun solve1(program: List<Instruction>, initAcc: Long): Long {
    fun condFn(op: String, op1: Long, op2: Long) =
        if (op == "<") op1 < op2 else op1 > op2

    return program.fold(initAcc) { acc, (val op, val opd1, val cop, val copd) ->
        if (cop.isEmpty() || condFn(cop, acc, copd)) {
            if (op == "+") acc + opd1 else opd1 - acc
        } else {
            acc
        }
    }
}

fun solve2(program: List<Instruction>, result: Long): Long {
    fun mathOp(inst: Instruction, interval: Interval) =
        if (inst.op == "+") {
            Pair(interval.first - inst.opd1, interval.second - inst.opd1)
        } else {
            Pair(inst.opd1 - interval.second, inst.opd1 - interval.first)
        }

    fun ltOp(d: Long, interval: Interval): Interval? {
        val dMinus1 = d - 1
        val [a, b] = interval
        return when {
            b < d -> interval
            dMinus1 < a -> null
            else -> Pair(a, min(b, dMinus1))
        }
    }

    fun gtOp(d: Long, interval: Interval): Interval? {
        val dPlus1 = d + 1
        val [a, b] = interval
        return when {
            d < a -> interval
            b < dPlus1 -> null
            else -> Pair(max(a, dPlus1), b)
        }
    }

    fun process(inst: Instruction, interval: Interval) =
        mathOp(inst, interval)
            .let { int1 ->
                when (inst.cop) {
                    "<" -> listOf(ltOp(inst.copd, int1), gtOp(inst.copd - 1, interval))
                    ">" -> listOf(gtOp(inst.copd, int1), ltOp(inst.copd + 1, interval))
                    else -> listOf(int1)
                }
            }.filterNotNull()

    fun shrink(intervals: List<Interval>): List<Interval> {
        val ret = mutableListOf<Interval>()
        for (e in intervals.sortedBy { it.first }) {
            if (ret.isEmpty()) {
                ret.add(e)
            } else {
                val [e1, e2] = e
                val [l1, l2] = ret.last()
                if (e1 <= l2 + 1) {
                    ret[ret.count() - 1] = Pair(l1, e2)
                } else {
                    ret.add(e)
                }
            }
        }
        return ret.toList()
    }

    return program
        .reversed()
        .fold(listOf(Pair(result, result))) { acc, inst ->
            shrink(acc.flatMap { process(inst, it) })
        }.sumOf { [a, b] -> b - a + 1 }
}

val program = readProgram(args[0])
println(solve1(program, 2026))
println(solve2(program, 2026))
