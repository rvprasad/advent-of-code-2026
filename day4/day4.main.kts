
import java.io.File

fun readBarcodes(filename: String) = File(filename).readLines()

fun isUniform(insts: Set<Char>): Boolean {
    val len = insts.count()
    return len == 1 || (len == 2 && insts.contains('?'))
}

fun canFold(
    barcode: String,
    span: Int,
) = barcode
    .withIndex()
    .groupBy({ it.index % span }, { it.value })
    .all { isUniform(it.value.toSet()) }

fun countMinNumOfInstructions(barcode: String) =
    (1..(barcode.count() + 1))
        .first { canFold(barcode, it) }

fun solve1(barcodes: List<String>) = barcodes.sumOf { countMinNumOfInstructions(it) }

fun solve2(barcode: String) = countMinNumOfInstructions(barcode)

val barcodes = readBarcodes(args[0])
println(solve1(barcodes))
println(solve2(barcodes.joinToString("")))
