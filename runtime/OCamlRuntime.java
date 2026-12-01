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

    // Comparisons for operands whose type isn't known when compiling. A value's
    // class says what it is: unit is null, int is a Long, float is a Double,
    // arrays are Object[], tuples, records and variants are OCamlObject, and
    // anything else is a function.

    public static boolean equal(Object a, Object b) {
        return order(a, b) == 0;
    }

    public static boolean notEqual(Object a, Object b) {
        return !equal(a, b);
    }

    public static boolean lessThan(Object a, Object b) {
        return order(a, b) == -1;
    }

    public static boolean greaterThan(Object a, Object b) {
        return order(a, b) == 1;
    }

    public static boolean lessOrEqual(Object a, Object b) {
        int order = order(a, b);
        return order == -1 || order == 0;
    }

    public static boolean greaterOrEqual(Object a, Object b) {
        int order = order(a, b);
        return order == 0 || order == 1;
    }

    // == compares identities. OCaml's ints, bools and chars aren't references, so
    // they compare by value even though they're boxed here. Floats do too, to
    // match what compiled code does when it knows the type. So do constant
    // constructors, which OCaml also represents without a reference.
    public static boolean same(Object a, Object b) {
        if (a instanceof OCamlObject x && x.fields.length == 0)
            return equal(a, b);
        if (a instanceof Long || a instanceof Boolean || a instanceof Character || a instanceof Double)
            return equal(a, b);
        return a == b;
    }

    public static boolean notSame(Object a, Object b) {
        return !same(a, b);
    }

    // the result of order when neither value is less, greater or equal (nan)
    private static final int UNORDERED = 2;

    // -1, 0, 1 or UNORDERED. Both values must have the same OCaml type.
    private static int order(Object a, Object b) {
        if (a == null)
            return 0;
        if (a instanceof Long x)
            return Integer.signum(Long.compare(x, (Long) b));
        if (a instanceof Double) {
            // unlike Double.compare, these treat nan and -0.0 like OCaml does
            double x = (Double) a;
            double y = (Double) b;
            return x < y ? -1 : x > y ? 1 : x == y ? 0 : UNORDERED;
        }
        if (a instanceof Boolean x)
            return Integer.signum(Boolean.compare(x, (Boolean) b));
        if (a instanceof Character x)
            return Integer.signum(Character.compare(x, (Character) b));
        if (a instanceof String x)
            return compareStrings(x, (String) b);
        if (a instanceof Object[] x)
            return orderArrays(x, (Object[]) b);
        if (a instanceof OCamlObject x)
            return orderObjects(x, (OCamlObject) b);
        throw new IllegalArgumentException("compare: functional value");
    }

    // shorter arrays come first, then elements decide
    private static int orderArrays(Object[] a, Object[] b) {
        if (a.length != b.length)
            return Integer.signum(Integer.compare(a.length, b.length));
        for (int i = 0; i < a.length; i++) {
            int order = order(a[i], b[i]);
            if (order != 0)
                return order;
        }
        return 0;
    }

    // Constant constructors (the ones without fields) come before the others,
    // then the constructors are in declaration order, then the fields decide.
    // Tuples and records all have the same variantId, so only fields matter.
    private static int orderObjects(OCamlObject a, OCamlObject b) {
        boolean constant = a.fields.length == 0;
        if (constant != (b.fields.length == 0))
            return constant ? -1 : 1;
        if (a.variantId != b.variantId)
            return Integer.signum(Integer.compare(a.variantId, b.variantId));
        return orderArrays(a.fields, b.fields);
    }

    // OCaml orders strings by their UTF-8 bytes, which is the same as ordering by
    // code points. String.compareTo orders by UTF-16 units, which differs.
    public static int compareStrings(String a, String b) {
        int i = 0;
        while (i < a.length() && i < b.length()) {
            int x = a.codePointAt(i);
            int y = b.codePointAt(i);
            if (x != y)
                return x < y ? -1 : 1;
            i += Character.charCount(x);
        }
        return Integer.signum(Integer.compare(a.length(), b.length()));
    }

    private static IllegalArgumentException failure(String function, String text) {
        return new IllegalArgumentException(function + ": \"" + text + "\"");
    }
}
