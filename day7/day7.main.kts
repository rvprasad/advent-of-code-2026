import java.io.File

typealias Coord = Pair<Long, Long>
typealias Equation = Pair<LongArray, Coord>

fun readEquations(filename: String): Pair<List<Equation>, Map<String, Int>> {
    val lines = File(filename).readLines().map {
        it.replace(Regex("(and|is) "), "").split(" ", ",")
    }
    val loc2Idx = lines.fold(mutableMapOf<String, Int>()) { acc, l ->
        acc.putIfAbsent(l[0], acc.count())
        when (l[1]) {
            "at" -> acc
            "between" -> acc.also {
                it.putIfAbsent(l[2], it.count())
                it.putIfAbsent(l[3], it.count())
            }

            else -> acc.also {
                it.putIfAbsent(l[4], it.count())
            }
        }
    }.toMap()

    val numVars = loc2Idx.count()
    fun translate(l: List<String>) = when (l[1]) {
        "at" -> Equation(
            LongArray(numVars) { 0 },
            Coord(l[2].toLong(), l[3].toLong())
        )
            .apply { first[loc2Idx[l[0]]!!] = 1 }

        "between" -> Equation(
            LongArray(numVars) { 0 },
            Coord(0, 0)
        )
            .apply {
                first[loc2Idx[l[0]]!!] = 2
                first[loc2Idx[l[2]]!!] = (-1)
                first[loc2Idx[l[3]]!!] = (-1)
            }

        else -> Equation(
            LongArray(numVars) { 0 },
            Coord(l[1].toLong(), l[2].toLong())
        )
            .apply {
                first[loc2Idx[l[0]]!!] = 1
                first[loc2Idx[l[4]]!!] = (-1)
            }

    }

    return Pair(lines.map(::translate), loc2Idx)
}

fun Coord.add(other: Coord) = Coord(first + other.first, second + other.second)
fun Coord.sub(other: Coord) = Coord(first - other.first, second - other.second)
fun Coord.mul(c: Long) = Coord(first * c, second * c)
fun Coord.div(c: Long) = Coord(first / c, second / c)

fun LongArray.findIndexOfFirstNonZeroValue() = indexOfFirst { it != 0L }

fun solveVar(eqt: Equation, idx2Val: Map<Int, Coord>): Map<Int, Coord> {
    val idx = eqt.first.findIndexOfFirstNonZeroValue()
    val lhs = idx2Val.map { [i, v] ->
        v.mul(eqt.first[i])
    }.fold(Coord(0, 0)) { acc, it -> acc.add(it) }
    return idx2Val + Pair(idx, eqt.second.sub(lhs).div(eqt.first[idx]))
}

fun getMultipliers(a: Long, b: Long): Pair<Long, Long> {
    fun gcd(a: Long, b: Long): Long {
        val c = a % b
        return if (c == 0L) b else gcd(b, c)
    }

    val t = gcd(a, b)
    return Pair(a / t, b / t)
}

fun eliminate(eqt1: Equation, equations: List<Equation>): List<Equation> {
    val idx = eqt1.first.findIndexOfFirstNonZeroValue()
    val coeff1 = eqt1.first[idx]
    val [zeroCoeff, nonZeroCoeff] = equations.partition { it.first[idx] == 0L }
    return zeroCoeff + nonZeroCoeff.map { (val first, val second) ->
        val [mul2, mul1] = getMultipliers(coeff1, first[idx])
        Equation(
            eqt1.first.zip(first)
                .map { [c1, c2] -> c2 * mul2 - c1 * mul1 }
                .toLongArray(),
            second.mul(mul2).sub(eqt1.second.mul(mul1))
        )
    }
}

fun solve(equations: List<Equation>): Map<Int, Coord> {
    return if (equations.count() == 1)
        solveVar(equations[0], emptyMap())
    else {
        val eqt = equations.first()
        val others = equations.drop(1)
        solveVar(eqt, solve(eliminate(eqt, others)))
    }
}


val [equations, loc2Idx] = readEquations(args[0])
val idx2Val = solve(equations)
println(idx2Val[loc2Idx["SHOVEL"]])
println(idx2Val[loc2Idx["X"]])
