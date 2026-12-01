import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.MathContext;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.util.NoSuchElementException;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

// The predefined functions that are too awkward to write directly in Jasmin.
public final class OCamlRuntime {
    private OCamlRuntime() {
    }

    // OCaml formats floats with C's "%.12g", and then adds a "." if the result
    // would look like an int.
    public static String stringOfFloat(double value) {
        boolean negative = Double.doubleToRawLongBits(value) < 0;
        String sign = negative ? "-" : "";
        if (Double.isNaN(value))
            return sign + "nan";
        if (Double.isInfinite(value))
            return sign + "inf";
        if (value == 0)
            return sign + "0.";

        // BigDecimal holds the exact value, so halfway cases round to even like C
        BigDecimal rounded = new BigDecimal(value)
                .round(new MathContext(12, RoundingMode.HALF_EVEN))
                .stripTrailingZeros();
        int exponent = rounded.precision() - rounded.scale() - 1;
        if (exponent < -4 || exponent >= 12) {
            String mantissa = rounded.movePointLeft(exponent).toPlainString();
            return mantissa + String.format("e%+03d", exponent);
        }
        String plain = rounded.toPlainString();
        return plain.contains(".") ? plain : plain + ".";
    }

    // an optional sign and base prefix, then digits that may contain underscores
    private static final Pattern INT = Pattern.compile(
            "([+-]?)(?:0[xX]([0-9a-fA-F][0-9a-fA-F_]*)|0[oO]([0-7][0-7_]*)"
                    + "|0[bB]([01][01_]*)|0[uU]([0-9][0-9_]*)|([0-9][0-9_]*))");

    public static long intOfString(String text) {
        Matcher match = INT.matcher(text);
        if (!match.matches())
            throw failure("int_of_string", text);
        // the bases of the groups, starting from group 2
        int[] bases = { 16, 8, 2, 10, 10 };
        int group = 2;
        while (match.group(group) == null)
            group++;
        BigInteger value = new BigInteger(match.group(group).replace("_", ""), bases[group - 2]);
        if (match.group(1).equals("-"))
            value = value.negate();

        // Plain decimals must fit in a signed 63-bit int. With a prefix, all 63
        // bits can be written, so large values wrap around to negative ones.
        boolean decimal = group == 6;
        boolean fits = decimal ? value.bitLength() <= 62 : value.abs().bitLength() <= 63;
        if (!fits)
            throw failure("int_of_string", text);
        return value.longValue() << 1 >> 1;
    }

    private static final Pattern FLOAT = Pattern.compile(
            "[+-]?(?:(?i:inf|infinity|nan)"
                    + "|0[xX](?:[0-9a-fA-F]+(?:\\.[0-9a-fA-F]*)?|\\.[0-9a-fA-F]+)(?<exponent>[pP][+-]?[0-9]+)?"
                    + "|(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?)");

    public static double floatOfString(String text) {
        // OCaml ignores underscres anywhere, and leading (not trailing) spaces
        String number = text.replace("_", "").stripLeading();
        Matcher match = FLOAT.matcher(number);
        if (!match.matches())
            throw failure("float_of_string", text);
        boolean negative = number.startsWith("-");
        String unsigned = number.replaceFirst("^[+-]", "");
        String lower = unsigned.toLowerCase();
        if (lower.startsWith("inf"))
            return negative ? Double.NEGATIVE_INFINITY : Double.POSITIVE_INFINITY;
        // spelled out in bits, since Java folds -Double.NaN back to a positive NaN
        if (lower.equals("nan"))
            return Double.longBitsToDouble(negative ? 0xfff8000000000000L : 0x7ff8000000000000L);
        // Java requires an exponent on hexadecimal floats
        if (lower.startsWith("0x") && match.group("exponent") == null)
            number += "p0";
        return Double.parseDouble(number);
    }

    public static boolean boolOfString(String text) {
        if (text.equals("true"))
            return true;
        if (text.equals("false"))
            return false;
        throw failure("bool_of_string", text);
    }

    // Reads bytes up to a newline. Java's readers read ahead, so System.in is
    // used directly to avoid losing input.
    public static String readLine() {
        ByteArrayOutputStream line = new ByteArrayOutputStream();
        try {
            int next = System.in.read();
            if (next == -1)
                throw new NoSuchElementException("End_of_file");
            // the last line doesn't need to end in a newline
            while (next != -1 && next != '\n') {
                line.write(next);
                next = System.in.read();
            }
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        return line.toString(StandardCharsets.UTF_8);
    }

    private static IllegalArgumentException failure(String function, String text) {
        return new IllegalArgumentException(function + ": \"" + text + "\"");
    }
}
