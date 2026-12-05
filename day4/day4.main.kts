
import java.io.File

fun readBarcodes(filename: String) = File(filename).readLines()

fun Set<Char>.isUniform(): Boolean {
    val len = count()
    return len == 1 || (len == 2 && contains('?'))
}

fun canFold(
    barcode: String,
    span: Int,
) = (0..span).all { s ->
        barcode
            .filterIndexed { idx, _ -> (idx - s) % span == 0 }
            .toSet()
            .isUniform()
    }

fun countMinNumOfInstructions(barcode: String) =
    (1..(barcode.count() + 1))
        .first { canFold(barcode, it) }

fun solve1(barcodes: List<String>) = barcodes.sumOf { countMinNumOfInstructions(it) }

fun solve2(barcode: String) = countMinNumOfInstructions(barcode)

val barcodes = readBarcodes(args[0])
println(solve1(barcodes))
println(solve2(barcodes.joinToString("")))
