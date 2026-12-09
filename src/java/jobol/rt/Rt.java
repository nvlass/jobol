package jobol.rt;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.MathContext;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;

// Storage is a byte[] per program; numeric DISPLAY items are zoned decimal with
// ASCII overpunch ('p'..'y') on the last byte for negative values.
public final class Rt {
    private Rt() {}

    private static final MathContext MC = MathContext.DECIMAL128;
    private static InputStream stdinSrc;
    private static BufferedReader stdin;

    private static final Console SYSTEM_CONSOLE = new Console() {
        public void display(String s, boolean newline) {
            if (newline) System.out.println(s);
            else { System.out.print(s); System.out.flush(); }
        }

        public String accept() {
            try {
                synchronized (Rt.class) {
                    if (stdin == null || stdinSrc != System.in) {
                        stdinSrc = System.in;
                        stdin = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.ISO_8859_1));
                    }
                    String line = stdin.readLine();
                    return line == null ? "" : line;
                }
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }
    };

    private static final InheritableThreadLocal<Console> CONSOLE = new InheritableThreadLocal<>();

    // Installs c for this thread (null restores the default) and returns the previous one.
    public static Console setConsole(Console c) {
        Console prev = CONSOLE.get();
        CONSOLE.set(c);
        return prev;
    }

    // -Djobol.screen=ansi|line overrides the check for an interactive terminal.
    private static final Console DEFAULT_CONSOLE = isTerminal() ? new Terminal(System.out, System.in) : SYSTEM_CONSOLE;

    private static boolean isTerminal() {
        String mode = System.getProperty("jobol.screen", "");
        if (mode.equals("ansi")) return true;
        if (mode.equals("line")) return false;
        java.io.Console c = System.console();
        if (c == null) return false;
        try {
            return (Boolean) java.io.Console.class.getMethod("isTerminal").invoke(c); // JDK 22+
        } catch (ReflectiveOperationException e) {
            return true; // before JDK 22, System.console() is null unless attached to a terminal
        }
    }

    private static Console console() {
        Console c = CONSOLE.get();
        return c == null ? DEFAULT_CONSOLE : c;
    }

    public static void displayAt(String s, int line, int col, int attrs, int fg, int bg) {
        console().displayAt(s, line, col, attrs, fg, bg);
    }

    public static String acceptAt(int line, int col, int len, int attrs, int fg, int bg, int prompt, String initial) {
        return console().acceptAt(line, col, len, attrs, fg, bg, (char) prompt, initial);
    }

    // AT LLCC, or AT LLLCCC when the literal or data item has more than four digits.
    public static int atLine(int n, boolean wide) {
        return wide ? n / 1000 : n / 100;
    }

    public static int atCol(int n, boolean wide) {
        return wide ? n % 1000 : n % 100;
    }

    public static byte[] image(String s) {
        return s.getBytes(StandardCharsets.ISO_8859_1);
    }

    // INSPECT on a signed DISPLAY item sees its digits: an overpunched digit ('p'..'y') reads as plain.
    public static String unpunch(String s) {
        StringBuilder b = new StringBuilder(s);
        for (int i = 0; i < b.length(); i++) {
            char c = b.charAt(i);
            if (c >= 'p' && c <= 'y') b.setCharAt(i, (char) (c - 0x40));
        }
        return b.toString();
    }

    // ... and the sign goes back where it was once INSPECT has changed the digits.
    public static String repunch(String changed, String original) {
        StringBuilder b = new StringBuilder(changed);
        for (int i = 0; i < Math.min(b.length(), original.length()); i++) {
            char o = original.charAt(i), c = b.charAt(i);
            if (o >= 'p' && o <= 'y' && c >= '0' && c <= '9') b.setCharAt(i, (char) (c + 0x40));
        }
        return b.toString();
    }

    public static BigDecimal num(String lit) {
        return new BigDecimal(lit);
    }

    // Numeric "len" arguments are (format << 24) | digits: format 0 = DISPLAY (zoned, digits = bytes),
    // 1 = COMP-3 packed decimal, 2 = COMP/BINARY (big-endian, truncated to the PICTURE's digits),
    // 3 = COMP-5 (big-endian, truncated only by the binary size), and DISPLAY with SIGN LEADING:
    // 4 = overpunched on the first digit, 5 = SEPARATE, 6 = TRAILING SEPARATE.
    private static final int DIGITS = 0xFFFFFF;

    public static int byteLen(int len) {
        int d = len & DIGITS;
        switch (len >>> 24) {
            case 0: case 4: return d;
            case 5: case 6: return d + 1;
            case 1: return d / 2 + 1;
            default: return d <= 4 ? 2 : d <= 9 ? 4 : 8;
        }
    }

    private static BigDecimal getPacked(byte[] m, int off, int digits, int scale, boolean signed) {
        int n = digits / 2 + 1;
        long u = 0;
        for (int i = 0; i < n; i++) {
            int b = m[off + i] & 0xFF;
            int hi = b >> 4, lo = b & 0xF;
            u = u * 10 + (hi > 9 ? 0 : hi);
            if (i < n - 1) u = u * 10 + (lo > 9 ? 0 : lo);
        }
        int sign = m[off + n - 1] & 0xF;
        BigDecimal v = BigDecimal.valueOf(u, scale);
        return signed && (sign == 0xD || sign == 0xB) ? v.negate() : v;
    }

    private static void setPacked(byte[] m, int off, int digits, BigInteger u, boolean signed) {
        int n = digits / 2 + 1;
        String d = u.abs().mod(BigInteger.TEN.pow(digits)).toString();
        d = "0".repeat(2 * n - 1 - d.length()) + d;
        boolean neg = signed && u.signum() < 0 && !d.chars().allMatch(c -> c == '0');
        int sign = !signed ? 0xF : neg ? 0xD : 0xC;
        for (int i = 0; i < n; i++) {
            int hi = d.charAt(2 * i) - '0';
            int lo = i < n - 1 ? d.charAt(2 * i + 1) - '0' : sign;
            m[off + i] = (byte) (hi << 4 | lo);
        }
    }

    private static BigDecimal getBinary(byte[] m, int off, int bytes, int scale, boolean signed) {
        byte[] b = Arrays.copyOfRange(m, off, off + bytes);
        return new BigDecimal(signed ? new BigInteger(b) : new BigInteger(1, b), scale);
    }

    private static void setBinary(byte[] m, int off, int digits, BigInteger u, boolean signed, boolean byDigits) {
        int n = digits <= 4 ? 2 : digits <= 9 ? 4 : 8;
        if (!signed) u = u.abs();
        if (byDigits) {
            BigInteger lim = BigInteger.TEN.pow(digits);
            u = u.signum() < 0 ? u.negate().mod(lim).negate() : u.mod(lim);
        }
        byte[] b = u.toByteArray();
        for (int i = 0; i < n; i++) {
            int src = b.length - n + i;
            m[off + i] = src >= 0 ? b[src] : (byte) (u.signum() < 0 ? 0xFF : 0);
        }
    }

    public static BigDecimal getNum(byte[] m, int off, int len, int scale, boolean signed) {
        int fmt = len >>> 24;
        switch (fmt) {
            case 0: case 4: case 5: case 6: break;
            case 1: return getPacked(m, off, len & DIGITS, scale, signed);
            default: return getBinary(m, off, byteLen(len), scale, signed);
        }
        len &= DIGITS;
        if (len == 0) return BigDecimal.ZERO; // PIC P: no stored digits
        boolean neg = false;
        if (fmt == 5) neg = m[off++] == '-';
        else if (fmt == 6) neg = m[off + len] == '-';
        char[] d = new char[len];
        for (int i = 0; i < len; i++) {
            int b = m[off + i] & 0xFF;
            if (b >= 'p' && b <= 'y') { neg = true; b -= 0x40; }
            d[i] = (b >= '0' && b <= '9') ? (char) b : '0';
        }
        BigDecimal v = new BigDecimal(new BigInteger(new String(d)), scale);
        return neg && signed ? v.negate() : v;
    }

    public static void setNum(byte[] m, int off, int len, BigDecimal v, int scale, boolean signed, boolean rounded) {
        BigInteger u = v.setScale(scale, rounded ? RoundingMode.HALF_UP : RoundingMode.DOWN).unscaledValue();
        int fmt = len >>> 24;
        switch (fmt) {
            case 0: case 4: case 5: case 6: break;
            case 1: setPacked(m, off, len & DIGITS, u, signed); return;
            default: setBinary(m, off, len & DIGITS, u, signed, fmt == 2); return;
        }
        len &= DIGITS;
        int signAt = -1;
        if (fmt == 5) signAt = off++;
        else if (fmt == 6) signAt = off + len;
        String digits = u.abs().toString();
        if (digits.length() > len) digits = digits.substring(digits.length() - len);
        int pad = len - digits.length();
        boolean nonZero = false;
        for (int i = 0; i < pad; i++) m[off + i] = '0';
        for (int i = 0; i < digits.length(); i++) {
            char c = digits.charAt(i);
            if (c != '0') nonZero = true;
            m[off + pad + i] = (byte) c;
        }
        boolean neg = signed && u.signum() < 0 && nonZero;
        if (signAt >= 0) m[signAt] = (byte) (neg ? '-' : '+');
        else if (neg) m[fmt == 4 ? off : off + len - 1] += 0x40;
    }

    public static void setNumBlankWhenZero(byte[] m, int off, int len, BigDecimal v, int scale, boolean signed, boolean rounded) {
        if (v.setScale(scale, rounded ? RoundingMode.HALF_UP : RoundingMode.DOWN).signum() == 0) fill(m, off, len, " ");
        else setNum(m, off, len, v, scale, signed, rounded);
    }

    public static void setStrRight(byte[] m, int off, int len, String s) {
        len = byteLen(len);
        byte[] b = s.getBytes(StandardCharsets.ISO_8859_1);
        int n = Math.min(len, b.length);
        System.arraycopy(b, b.length - n, m, off + len - n, n);
        for (int i = 0; i < len - n; i++) m[off + i] = ' ';
    }

    // An alphanumeric-edited item: the source's characters go into the X, A and 9 positions, and
    // B, 0 and / are inserted as space, zero and slash.
    public static void setAlnumEdited(byte[] m, int off, int len, String s, String mask) {
        StringBuilder out = new StringBuilder(mask.length());
        int si = 0;
        for (int i = 0; i < mask.length(); i++) {
            char c = mask.charAt(i);
            if (c == 'B') out.append(' ');
            else if (c == '0' || c == '/') out.append(c);
            else out.append(si < s.length() ? s.charAt(si++) : ' ');
        }
        setStr(m, off, len, out.toString());
    }

    public static String getStr(byte[] m, int off, int len) {
        return new String(m, off, byteLen(len), StandardCharsets.ISO_8859_1);
    }

    public static void setStr(byte[] m, int off, int len, String s) {
        len = byteLen(len);
        byte[] b = s.getBytes(StandardCharsets.ISO_8859_1);
        int n = Math.min(len, b.length);
        System.arraycopy(b, 0, m, off, n);
        for (int i = n; i < len; i++) m[off + i] = ' ';
    }

    // A figurative constant fills the item with its pattern: one character, or ALL "literal" repeated.
    public static void fill(byte[] m, int off, int len, String pattern) {
        len = byteLen(len);
        int n = pattern.length();
        for (int i = 0; i < len; i++) m[off + i] = (byte) pattern.charAt(i % n);
    }

    public static void copyIn(byte[] m, int off, int len, String tpl) {
        len = byteLen(len);
        byte[] b = tpl.getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(b, 0, m, off, Math.min(len, b.length));
    }

    public static String displayNum(byte[] m, int off, int len, int scale, boolean signed) {
        BigDecimal v = getNum(m, off, len, scale, signed);
        len &= DIGITS;
        StringBuilder sb = new StringBuilder(len + 2);
        if (signed) sb.append(v.signum() < 0 ? '-' : '+');
        String d = pad(v.unscaledValue().abs().toString(), len);
        if (scale > len) sb.append('.').append("0".repeat(scale - len)).append(d);
        else if (scale > 0) sb.append(d, 0, len - scale).append('.').append(d, len - scale, len);
        else sb.append(d).append("0".repeat(-scale));
        return sb.toString();
    }

    // A P-scaled integer (99PPP) has a negative scale; its P positions are zeros here.
    public static String displayBlankWhenZero(byte[] m, int off, int len, int scale, boolean signed) {
        String s = getStr(m, off, len);
        return s.isBlank() ? s : displayNum(m, off, len, scale, signed);
    }

    public static String numToStr(BigDecimal v, int digits) {
        if (v.scale() < 0) v = v.setScale(0);
        return pad(v.unscaledValue().abs().toString(), digits);
    }

    public static BigDecimal strToNum(String s) {
        StringBuilder sb = new StringBuilder();
        boolean neg = s.contains("CR") || s.contains("DB");
        boolean dot = false;
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (c >= '0' && c <= '9') sb.append(c);
            else if (c == '.' && !dot) { sb.append(c); dot = true; }
            else if (c == '-') neg = true;
        }
        if (sb.length() == 0 || sb.toString().equals(".")) return BigDecimal.ZERO;
        BigDecimal v = new BigDecimal(sb.toString());
        return neg ? v.negate() : v;
    }

    public static void setEdited(byte[] m, int off, int len, BigDecimal v, String mask) {
        setStr(m, off, len, edit(v, mask));
    }

    // ACCEPT FROM DATE (YYMMDD), DAY (YYDDD), DAY-OF-WEEK (1 is Monday), TIME (HHMMSShh).
    public static String acceptFrom(String what) {
        java.time.LocalDateTime t = java.time.LocalDateTime.now();
        switch (what) {
            case "DATE": return String.format("%02d%02d%02d", t.getYear() % 100, t.getMonthValue(), t.getDayOfMonth());
            case "DATE YYYYMMDD": return String.format("%04d%02d%02d", t.getYear(), t.getMonthValue(), t.getDayOfMonth());
            case "DAY": return String.format("%02d%03d", t.getYear() % 100, t.getDayOfYear());
            case "DAY YYYYDDD": return String.format("%04d%03d", t.getYear(), t.getDayOfYear());
            case "DAY-OF-WEEK": return String.valueOf(t.getDayOfWeek().getValue());
            case "TIME": return String.format("%02d%02d%02d%02d", t.getHour(), t.getMinute(), t.getSecond(), t.getNano() / 10_000_000);
            default: throw new IllegalArgumentException("ACCEPT FROM " + what);
        }
    }

    public static String left(String s, int n) {
        return s.length() > n ? s.substring(0, n) : s;
    }

    public static void fail(String msg) {
        throw new IllegalStateException(msg);
    }

    public static BigDecimal round(BigDecimal v, int scale) {
        return v.setScale(scale, RoundingMode.HALF_UP);
    }

    public static void setEditedBlankWhenZero(byte[] m, int off, int len, BigDecimal v, String mask) {
        String e = edit(v, mask);
        setStr(m, off, len, strToNum(e).signum() == 0 ? "" : e);
    }

    // A mask may start with a locale header: \u0001, the decimal point ('.' or ','), the currency
    // sign, \u0002. The mask itself always uses '.' and '$'.
    public static String edit(BigDecimal v, String mask) {
        if (mask.isEmpty() || mask.charAt(0) != '\u0001') return editP(v, mask);
        int end = mask.indexOf('\u0002');
        boolean comma = mask.charAt(1) == ',';
        String currency = mask.substring(2, end);
        String out = editP(v, mask.substring(end + 1));
        StringBuilder sb = new StringBuilder(out.length());
        for (int i = 0; i < out.length(); i++) {
            char c = out.charAt(i);
            if (comma && c == '.') sb.append(',');
            else if (comma && c == ',') sb.append('.');
            else if (c == '$') sb.append(currency);
            else sb.append(c);
        }
        return sb.toString();
    }

    // P is a digit position that is not printed: ZZZPP shows hundreds, PPZZ hundredths of a hundredth.
    private static String editP(BigDecimal v, String mask) {
        int p = mask.indexOf('P');
        if (p < 0) return new Editor(v, mask).run();
        int k = 0, after = 0;
        for (int i = 0; i < mask.length(); i++) {
            char c = mask.charAt(i);
            if (c == 'P') k++;
            else if (i > p && "9Z*".indexOf(c) >= 0) after++;
        }
        boolean leading = true;
        for (int i = 0; i < p; i++) if ("9Z*".indexOf(mask.charAt(i)) >= 0) leading = false;
        if (leading) return new Editor(v.movePointRight(k + after), mask.replaceAll("[PV]", "")).run();
        return new Editor(v.movePointLeft(k), mask.replace("P", "")).run();
    }

    // DECIMAL-POINT IS COMMA: an edited value read back as a number.
    public static String swapPoint(String s) {
        StringBuilder sb = new StringBuilder(s.length());
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            sb.append(c == '.' ? ',' : c == ',' ? '.' : c);
        }
        return sb.toString();
    }

    // CLASS name: every character of s is one of chars.
    public static boolean inClass(String s, String chars) {
        for (int i = 0; i < s.length(); i++) if (chars.indexOf(s.charAt(i)) < 0) return false;
        return true;
    }

    // A SPECIAL-NAMES switch (SWITCH-1 ON STATUS IS ...): on when SET to ON, or else when the system
    // property or the environment variable of that name (with _ for -) is ON, YES, TRUE or 1.
    private static final java.util.Map<String, Boolean> SWITCHES = new java.util.concurrent.ConcurrentHashMap<>();

    // SET switch TO ON | OFF: holds for the rest of the run, over the property or environment.
    public static void setSwitch(String name, boolean on) {
        SWITCHES.put(name, on);
    }

    public static boolean switchOn(String name) {
        Boolean set = SWITCHES.get(name);
        if (set != null) return set;
        String v = System.getProperty(name);
        if (v == null) v = System.getenv(name.replace('-', '_'));
        return v != null && (v.equalsIgnoreCase("ON") || v.equalsIgnoreCase("YES") || v.equalsIgnoreCase("TRUE") || v.equals("1"));
    }

    private static final class Editor {
        final String mask;
        final boolean neg;
        final int n;
        char flt = 0;
        int fltStart = -1, fltEnd = -1;
        final StringBuilder out;
        boolean sig = false;
        int floatSlot = -1;
        boolean floatPlaced;
        final char floatSym;
        String ds;
        int di = 0;

        Editor(BigDecimal v, String mask) {
            this.mask = mask;
            this.neg = v.signum() < 0;
            this.n = mask.length();
            this.out = new StringBuilder(n);
            for (int i = 0; i + 1 < n; i++) {
                char c = mask.charAt(i);
                if ((c == '$' || c == '+' || c == '-') && mask.charAt(i + 1) == c) {
                    flt = c;
                    fltStart = i;
                    int j = i;
                    // The string goes on over insertion commas and the decimal point: in $$$.$$ all five are digit positions.
                    while (j < n && (mask.charAt(j) == c || (",.V".indexOf(mask.charAt(j)) >= 0 && j + 1 < n && mask.charAt(j + 1) == c))) j++;
                    fltEnd = j;
                    break;
                }
            }
            floatPlaced = flt == 0;
            floatSym = flt == '$' ? '$' : (neg ? '-' : (flt == '+' ? '+' : ' '));
            int intDigits = 0, fracDigits = 0;
            boolean after = false;
            for (int i = 0; i < n; i++) {
                char c = mask.charAt(i);
                if (c == '.' || c == 'V') after = true;
                else if (c == '9' || c == 'Z' || c == '*' || (c == flt && i > fltStart && i < fltEnd)) {
                    if (after) fracDigits++; else intDigits++;
                }
            }
            String d = v.abs().setScale(fracDigits, RoundingMode.DOWN).unscaledValue().toString();
            int total = intDigits + fracDigits;
            if (d.length() > total) d = d.substring(d.length() - total);
            ds = pad(d, total);
        }

        void place() {
            if (!sig && !floatPlaced && floatSlot >= 0) {
                out.setCharAt(floatSlot, floatSym);
                floatPlaced = true;
            }
            sig = true;
        }

        String run() {
            char fillCh = mask.indexOf('*') >= 0 ? '*' : ' ';
            if (mask.indexOf('9') < 0 && ds.chars().allMatch(c -> c == '0')) {
                if (fillCh == ' ') return " ".repeat(n - count('V') - count('S') - count('P'));
                StringBuilder sb = new StringBuilder(n);
                for (int i = 0; i < n; i++) {
                    char c = mask.charAt(i);
                    if (c != 'V' && c != 'S' && c != 'P') sb.append(c == '.' ? '.' : '*');
                }
                return sb.toString();
            }
            // whether a Z, * or floating symbol has come before: insertion characters there, before
            // any significant digit, are replaced by the fill character
            boolean suppressing = false;
            for (int i = 0; i < n; i++) {
                char c = mask.charAt(i);
                boolean inFloat = i >= fltStart && i < fltEnd;
                if (inFloat && c == flt) {
                    suppressing = true;
                    if (i == fltStart) { floatSlot = out.length(); out.append(' '); continue; }
                    char d = ds.charAt(di++);
                    if (!sig && d == '0') { floatSlot = out.length(); out.append(' '); }
                    else { place(); out.append(d); }
                    continue;
                }
                switch (c) {
                    case '9': place(); out.append(ds.charAt(di++)); break;
                    case 'Z': case '*': {
                        suppressing = true;
                        char d = ds.charAt(di++);
                        if (!sig && d == '0') out.append(c == '*' ? '*' : ' ');
                        else { place(); out.append(d); }
                        break;
                    }
                    case ',':
                        if (sig) out.append(',');
                        else { if (floatSlot >= 0) floatSlot = out.length(); out.append(fillCh); }
                        break;
                    case '.': place(); out.append('.'); break;
                    case 'V': place(); break;
                    case 'B': case '0': case '/':
                        if (!sig && suppressing) {
                            if (floatSlot >= 0) floatSlot = out.length();
                            out.append(fillCh);
                        } else out.append(c == 'B' ? ' ' : c);
                        break;
                    case '+': out.append(neg ? '-' : '+'); break;
                    case '-': out.append(neg ? '-' : ' '); break;
                    case 'C':
                        if (i + 1 < n && mask.charAt(i + 1) == 'R') { out.append(neg ? "CR" : "  "); i++; }
                        break;
                    case 'D':
                        if (i + 1 < n && mask.charAt(i + 1) == 'B') { out.append(neg ? "DB" : "  "); i++; }
                        break;
                    case 'S': case 'P': break;
                    default: out.append(c);
                }
            }
            if (!floatPlaced && floatSlot >= 0) out.setCharAt(floatSlot, floatSym);
            return out.toString();
        }

        int count(char c) {
            int k = 0;
            for (int i = 0; i < n; i++) if (mask.charAt(i) == c) k++;
            return k;
        }
    }

    public static BigDecimal div(BigDecimal a, BigDecimal b) {
        if (b.signum() == 0) throw new ArithmeticException("COBOL: division by zero");
        return a.divide(b, MC);
    }

    // ON SIZE ERROR: once aligned to the receiver's decimals (rounded or truncated), the value needs
    // more digits than the receiver has.
    public static boolean sizeError(BigDecimal v, int digits, int scale, boolean rounded) {
        BigInteger u = v.setScale(scale, rounded ? RoundingMode.HALF_UP : RoundingMode.DOWN).unscaledValue();
        return u.abs().compareTo(BigInteger.TEN.pow(digits)) >= 0;
    }

    public static BigDecimal pow(BigDecimal a, BigDecimal b) {
        try {
            return a.pow(b.intValueExact(), MC);
        } catch (ArithmeticException e) {
            return new BigDecimal(Math.pow(a.doubleValue(), b.doubleValue()), MC);
        }
    }

    public static int cmpStr(String a, String b) {
        int n = Math.max(a.length(), b.length());
        for (int i = 0; i < n; i++) {
            char x = i < a.length() ? a.charAt(i) : ' ';
            char y = i < b.length() ? b.charAt(i) : ' ';
            if (x != y) return x < y ? -1 : 1;
        }
        return 0;
    }

    // weights: a PROGRAM COLLATING SEQUENCE, the weight of character c at index c.
    public static int cmpStrColl(String a, String b, String weights) {
        int n = Math.max(a.length(), b.length());
        for (int i = 0; i < n; i++) {
            char x = weights.charAt(i < a.length() ? a.charAt(i) & 0xff : ' ');
            char y = weights.charAt(i < b.length() ? b.charAt(i) & 0xff : ' ');
            if (x != y) return x < y ? -1 : 1;
        }
        return 0;
    }

    public static int cmpFigColl(String a, String pattern, String weights) {
        int n = pattern.length();
        for (int i = 0; i < a.length(); i++) {
            char x = weights.charAt(a.charAt(i) & 0xff), y = weights.charAt(pattern.charAt(i % n) & 0xff);
            if (x != y) return x < y ? -1 : 1;
        }
        return 0;
    }

    public static int cmpFig(String a, String pattern) {
        int n = pattern.length();
        for (int i = 0; i < a.length(); i++) {
            char x = a.charAt(i), y = pattern.charAt(i % n);
            if (x != y) return x < y ? -1 : 1;
        }
        return 0;
    }

    public static boolean isNumeric(String s, boolean signed, int len) {
        if (s.isEmpty()) return false;
        int fmt = signed ? len >>> 24 : 0;
        int first = 0, last = s.length() - 1;
        if (fmt == 5 || fmt == 6) {
            char c = s.charAt(fmt == 5 ? first++ : last--);
            if (c != '+' && c != '-') return false;
        }
        int punch = !signed || fmt >= 5 ? -1 : fmt == 4 ? first : last;
        for (int i = first; i <= last; i++) {
            char c = s.charAt(i);
            boolean ok = (c >= '0' && c <= '9') || (i == punch && c >= 'p' && c <= 'y');
            if (!ok) return false;
        }
        return last >= first;
    }

    public static boolean isAlphabeticUpper(String s) {
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (!(c == ' ' || (c >= 'A' && c <= 'Z'))) return false;
        }
        return true;
    }

    public static boolean isAlphabeticLower(String s) {
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (!(c == ' ' || (c >= 'a' && c <= 'z'))) return false;
        }
        return true;
    }

    public static boolean isAlphabetic(String s) {
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (!(c == ' ' || (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z'))) return false;
        }
        return true;
    }

    public static int toInt(BigDecimal v) {
        return v.intValue();
    }

    public static int odoCount(BigDecimal v, int max, String name) {
        int n = v.intValue();
        if (n < 0 || n > max || v.signum() != 0 && v.compareTo(BigDecimal.valueOf(n)) != 0) {
            throw new IndexOutOfBoundsException("COBOL: OCCURS DEPENDING ON value " + v.toPlainString()
                + " out of range 0.." + max + " for " + name);
        }
        return n;
    }

    public static int sub(BigDecimal idx, int count, String name) {
        int i = idx.intValue();
        if (i < 1 || i > count) throw new IndexOutOfBoundsException("COBOL: subscript " + i + " out of range 1.." + count + " for " + name);
        return i - 1;
    }

    public static int rmStart(BigDecimal start, int fieldLen) {
        int s = start.intValue();
        if (s < 1 || s > fieldLen) throw new IndexOutOfBoundsException("COBOL: reference modification start " + s + " out of range 1.." + fieldLen);
        return s - 1;
    }

    public static int rmLen(BigDecimal start, BigDecimal len, int fieldLen) {
        int s = start.intValue(), l = len.intValue();
        if (l < 1 || s - 1 + l > fieldLen) throw new IndexOutOfBoundsException("COBOL: reference modification length " + l + " out of range");
        return l;
    }

    public static int rmRest(BigDecimal start, int fieldLen) {
        return fieldLen - start.intValue() + 1;
    }

    // ---------------------------------------------------------------- STRING / UNSTRING

    // STRING parts DELIMITED BY delims (null = SIZE) INTO the field at m/off/len, from 1-based ptr.
    // Returns (new pointer << 1) | overflow.
    public static int stringInto(byte[] m, int off, int len, String[] parts, String[] delims, int ptr) {
        len = byteLen(len);
        int p = ptr - 1;
        if (p < 0 || p >= len) return (ptr << 1) | 1;
        boolean overflow = false;
        outer:
        for (int i = 0; i < parts.length; i++) {
            String t = parts[i];
            if (delims[i] != null && !delims[i].isEmpty()) {
                int k = t.indexOf(delims[i]);
                if (k >= 0) t = t.substring(0, k);
            }
            for (int j = 0; j < t.length(); j++) {
                if (p >= len) { overflow = true; break outer; }
                m[off + p++] = (byte) t.charAt(j);
            }
        }
        return ((p + 1) << 1) | (overflow ? 1 : 0);
    }

    // UNSTRING src: fills parts/foundDelims/counts per receiving field and returns
    // {fields filled, new pointer, overflow (0/1)}. Without delimiters each field takes sizes[i] characters.
    public static int[] unstring(String src, String[] delims, boolean[] all, int[] sizes, int ptr,
                                 String[] parts, String[] foundDelims, int[] counts) {
        int pos = ptr - 1, filled = 0;
        if (pos < 0 || pos >= src.length()) return new int[] {0, ptr, 1};
        while (filled < parts.length && pos < src.length()) {
            int bestAt = -1, bestDelim = -1;
            if (delims.length == 0) {
                int end = Math.min(src.length(), pos + sizes[filled]);
                parts[filled] = src.substring(pos, end);
                foundDelims[filled] = "";
                counts[filled] = end - pos;
                pos = end;
                filled++;
                continue;
            }
            for (int at = pos; at < src.length() && bestAt < 0; at++) {
                for (int d = 0; d < delims.length; d++) {
                    if (!delims[d].isEmpty() && src.startsWith(delims[d], at)) { bestAt = at; bestDelim = d; break; }
                }
            }
            int end = bestAt < 0 ? src.length() : bestAt;
            parts[filled] = src.substring(pos, end);
            counts[filled] = end - pos;
            if (bestAt < 0) {
                foundDelims[filled] = "";
                pos = src.length();
            } else {
                String d = delims[bestDelim];
                foundDelims[filled] = d;
                pos = end + d.length();
                if (all[bestDelim]) while (src.startsWith(d, pos)) pos += d.length();
            }
            filled++;
        }
        return new int[] {filled, pos + 1, pos < src.length() ? 1 : 0};
    }

    // ---------------------------------------------------------------- intrinsic functions

    public static BigDecimal numFn(String name, BigDecimal[] a) {
        switch (name) {
            case "INTEGER": return a[0].setScale(0, RoundingMode.FLOOR);
            case "INTEGER-PART": return a[0].setScale(0, RoundingMode.DOWN);
            case "ABS": return a[0].abs();
            case "MOD": return a[0].subtract(a[1].multiply(a[0].divide(a[1], 0, RoundingMode.FLOOR)));
            case "REM": return a[0].subtract(a[1].multiply(a[0].divide(a[1], 0, RoundingMode.DOWN)));
            case "SQRT": return a[0].sqrt(MathContext.DECIMAL128);
            case "MAX": { BigDecimal r = a[0]; for (BigDecimal x : a) if (x.compareTo(r) > 0) r = x; return r; }
            case "MIN": { BigDecimal r = a[0]; for (BigDecimal x : a) if (x.compareTo(r) < 0) r = x; return r; }
            case "SUM": { BigDecimal r = BigDecimal.ZERO; for (BigDecimal x : a) r = r.add(x); return r; }
            case "MEAN": return mean(a);
            case "ACOS": return dbl(Math.acos(a[0].doubleValue()));
            case "ASIN": return dbl(Math.asin(a[0].doubleValue()));
            case "ATAN": return dbl(Math.atan(a[0].doubleValue()));
            case "COS": return dbl(Math.cos(a[0].doubleValue()));
            case "SIN": return dbl(Math.sin(a[0].doubleValue()));
            case "TAN": return dbl(Math.tan(a[0].doubleValue()));
            case "LOG": return dbl(Math.log(a[0].doubleValue()));
            case "LOG10": return dbl(Math.log10(a[0].doubleValue()));
            case "FACTORIAL": {
                BigDecimal r = BigDecimal.ONE;
                for (int i = 2; i <= a[0].intValueExact(); i++) r = r.multiply(BigDecimal.valueOf(i));
                return r;
            }
            case "ANNUITY": {
                BigDecimal rate = a[0], n = a[1];
                if (rate.signum() == 0) return BigDecimal.ONE.divide(n, MathContext.DECIMAL128);
                BigDecimal disc = BigDecimal.ONE.divide(BigDecimal.ONE.add(rate).pow(n.intValueExact()), MathContext.DECIMAL128);
                return rate.divide(BigDecimal.ONE.subtract(disc), MathContext.DECIMAL128);
            }
            case "PRESENT-VALUE": {
                BigDecimal f = BigDecimal.ONE.add(a[0]), d = BigDecimal.ONE, r = BigDecimal.ZERO;
                for (int k = 1; k < a.length; k++) {
                    d = d.multiply(f);
                    r = r.add(a[k].divide(d, MathContext.DECIMAL128));
                }
                return r;
            }
            case "RANDOM": {
                if (a.length > 0) random = new java.util.Random(a[0].longValue());
                else if (random == null) random = new java.util.Random();
                return dbl(random.nextDouble());
            }
            case "DATE-OF-INTEGER": {
                java.time.LocalDate d = dateOfInteger(a[0]);
                return d == null ? BigDecimal.ZERO : BigDecimal.valueOf(d.getYear() * 10000L + d.getMonthValue() * 100 + d.getDayOfMonth());
            }
            case "DAY-OF-INTEGER": {
                java.time.LocalDate d = dateOfInteger(a[0]);
                return d == null ? BigDecimal.ZERO : BigDecimal.valueOf(d.getYear() * 1000L + d.getDayOfYear());
            }
            case "INTEGER-OF-DATE": {
                long v = a[0].longValue();
                try {
                    return integerOfDate(java.time.LocalDate.of((int) (v / 10000), (int) (v / 100 % 100), (int) (v % 100)));
                } catch (java.time.DateTimeException e) { return BigDecimal.ZERO; }
            }
            case "INTEGER-OF-DAY": {
                long v = a[0].longValue();
                try {
                    return integerOfDate(java.time.LocalDate.ofYearDay((int) (v / 1000), (int) (v % 1000)));
                } catch (java.time.DateTimeException e) { return BigDecimal.ZERO; }
            }
            case "MEDIAN": {
                BigDecimal[] s = a.clone();
                Arrays.sort(s);
                int m = s.length / 2;
                return s.length % 2 == 1 ? s[m] : s[m - 1].add(s[m]).divide(BigDecimal.valueOf(2));
            }
            case "MIDRANGE": return numFn("MAX", a).add(numFn("MIN", a)).divide(BigDecimal.valueOf(2));
            case "RANGE": return numFn("MAX", a).subtract(numFn("MIN", a));
            case "VARIANCE": return variance(a);
            case "STANDARD-DEVIATION": return variance(a).sqrt(MathContext.DECIMAL128);
            case "ORD-MAX": { int r = 0; for (int i = 1; i < a.length; i++) if (a[i].compareTo(a[r]) > 0) r = i; return BigDecimal.valueOf(r + 1); }
            case "ORD-MIN": { int r = 0; for (int i = 1; i < a.length; i++) if (a[i].compareTo(a[r]) < 0) r = i; return BigDecimal.valueOf(r + 1); }
            default: throw new IllegalArgumentException("FUNCTION " + name);
        }
    }

    // An argument outside a function's domain (ACOS(2), LOG(0)) gives an undefined result: 0.
    private static BigDecimal dbl(double d) { return Double.isFinite(d) ? new BigDecimal(Double.toString(d)) : BigDecimal.ZERO; }

    // FUNCTION RANDOM: RANDOM(seed) starts a new sequence, RANDOM alone continues the current one.
    private static java.util.Random random;

    // COBOL integer dates count days from 1601-01-01 (day 1) to 9999-12-31.
    private static final java.time.LocalDate DAY_ONE = java.time.LocalDate.of(1601, 1, 1);
    private static final long LAST_DAY = java.time.temporal.ChronoUnit.DAYS.between(DAY_ONE, java.time.LocalDate.of(9999, 12, 31)) + 1;

    private static java.time.LocalDate dateOfInteger(BigDecimal n) {
        long v = n.longValue();
        return v < 1 || v > LAST_DAY ? null : DAY_ONE.plusDays(v - 1);
    }

    private static BigDecimal integerOfDate(java.time.LocalDate d) {
        if (d.getYear() < 1601 || d.getYear() > 9999) return BigDecimal.ZERO;
        return BigDecimal.valueOf(java.time.temporal.ChronoUnit.DAYS.between(DAY_ONE, d) + 1);
    }

    private static BigDecimal mean(BigDecimal[] a) {
        BigDecimal s = BigDecimal.ZERO;
        for (BigDecimal x : a) s = s.add(x);
        return s.divide(BigDecimal.valueOf(a.length), MathContext.DECIMAL128);
    }

    // The population variance: the mean of the squared deviations from the mean.
    private static BigDecimal variance(BigDecimal[] a) {
        BigDecimal m = mean(a), s = BigDecimal.ZERO;
        for (BigDecimal x : a) { BigDecimal d = x.subtract(m); s = s.add(d.multiply(d)); }
        return s.divide(BigDecimal.valueOf(a.length), MathContext.DECIMAL128);
    }

    // The 1-based position of the first largest (sign 1) or smallest (sign -1) argument.
    private static int ordStr(String[] a, int sign) {
        int r = 0;
        for (int i = 1; i < a.length; i++) if (Integer.signum(cmpStr(a[i], a[r])) == sign) r = i;
        return r;
    }

    public static BigDecimal strNumFn(String name, String[] a) {
        switch (name) {
            case "ORD-MAX": return BigDecimal.valueOf(ordStr(a, 1) + 1);
            case "ORD-MIN": return BigDecimal.valueOf(ordStr(a, -1) + 1);
            case "LENGTH": return BigDecimal.valueOf(a[0].length());
            case "NUMVAL": case "NUMVAL-C": return numval(a[0]);
            case "ORD": return BigDecimal.valueOf((a[0].isEmpty() ? 0 : a[0].charAt(0) & 0xFF) + 1);
            default: throw new IllegalArgumentException("FUNCTION " + name);
        }
    }

    private static BigDecimal numval(String s) {
        String t = s.strip().replace(",", "").replace("$", "").replace(" ", "");
        boolean neg = false;
        if (t.endsWith("CR") || t.endsWith("DB")) { neg = true; t = t.substring(0, t.length() - 2); }
        if (t.endsWith("-")) { neg = true; t = t.substring(0, t.length() - 1); }
        if (t.endsWith("+")) t = t.substring(0, t.length() - 1);
        if (t.isEmpty()) return BigDecimal.ZERO;
        try {
            BigDecimal v = new BigDecimal(t);
            return neg ? v.negate() : v;
        } catch (NumberFormatException e) {
            return BigDecimal.ZERO;
        }
    }

    public static String strFn(String name, String[] a) {
        switch (name) {
            case "UPPER-CASE": return a[0].toUpperCase();
            case "LOWER-CASE": return a[0].toLowerCase();
            case "REVERSE": return new StringBuilder(a[0]).reverse().toString();
            case "TRIM":
                if (a.length > 1 && a[1].equals("LEADING")) return a[0].stripLeading();
                if (a.length > 1 && a[1].equals("TRAILING")) return a[0].stripTrailing();
                return a[0].strip();
            case "CHAR": return String.valueOf((char) (strToNum(a[0]).intValue() - 1));
            case "CONCATENATE": return String.join("", a);
            case "MAX": return a[ordStr(a, 1)];
            case "MIN": return a[ordStr(a, -1)];
            case "CURRENT-DATE": {
                java.time.ZonedDateTime t = java.time.ZonedDateTime.now();
                int offMin = t.getOffset().getTotalSeconds() / 60;
                return String.format("%04d%02d%02d%02d%02d%02d%02d%c%02d%02d", t.getYear(), t.getMonthValue(),
                    t.getDayOfMonth(), t.getHour(), t.getMinute(), t.getSecond(), t.getNano() / 10_000_000,
                    offMin < 0 ? '-' : '+', Math.abs(offMin) / 60, Math.abs(offMin) % 60);
            }
            default: throw new IllegalArgumentException("FUNCTION " + name);
        }
    }

    // Reference modification of a function result: FUNCTION CURRENT-DATE(1:8).
    public static String substr(String s, BigDecimal start, BigDecimal len) {
        int st = rmStart(start, s.length());
        int n = len == null ? rmRest(start, s.length()) : rmLen(start, len, s.length());
        return s.substring(st, st + n);
    }

    // ---------------------------------------------------------------- CALL

    private static final java.util.Map<String, Class<?>> PROGRAMS = new java.util.concurrent.ConcurrentHashMap<>();

    private static final InheritableThreadLocal<java.util.function.BiFunction<String, ProgramLoader, Class<?>>> RESOLVER =
        new InheritableThreadLocal<>();

    private static final ClassValue<java.lang.reflect.Method> CALL_METHOD = new ClassValue<>() {
        protected java.lang.reflect.Method computeValue(Class<?> c) {
            try {
                return c.getMethod("call", byte[][].class, int[].class);
            } catch (NoSuchMethodException e) {
                return null;
            }
        }
    };

    // The JVM class name the compiler gives a PROGRAM-ID.
    public static String className(String programId) {
        String s = programId.strip().toUpperCase().replaceAll("[^A-Za-z0-9_$]", "_");
        return !s.isEmpty() && Character.isDigit(s.charAt(0)) ? "_" + s : s;
    }

    // Makes a loaded program callable by name; a later registration of the same name replaces it.
    public static void register(Class<?> program) {
        PROGRAMS.put(program.getName(), program);
    }

    // Installs a fallback that finds (e.g. compiles) programs not loaded yet, for this thread and the
    // threads it starts. It receives the class name and the caller's ProgramLoader (or null) to define
    // the program in. Returns the previous one.
    public static java.util.function.BiFunction<String, ProgramLoader, Class<?>> setResolver(
            java.util.function.BiFunction<String, ProgramLoader, Class<?>> r) {
        java.util.function.BiFunction<String, ProgramLoader, Class<?>> prev = RESOLVER.get();
        RESOLVER.set(r);
        return prev;
    }

    // Lookup order: the caller's own ProgramLoader, registered programs, the resolver, then classes
    // visible to the caller's class loader.
    private static Class<?> resolve(String name, Class<?> caller) {
        String cn = className(name);
        ClassLoader cl = caller.getClassLoader();
        ProgramLoader own = cl instanceof ProgramLoader ? (ProgramLoader) cl : null;
        Class<?> c = own == null ? null : own.program(cn);
        if (c == null) c = PROGRAMS.get(cn);
        if (c == null && RESOLVER.get() != null) c = RESOLVER.get().apply(cn, own);
        if (c == null) {
            try {
                c = Class.forName(cn, true, cl);
            } catch (ClassNotFoundException | LinkageError e) {
                return null;
            }
        }
        return CALL_METHOD.get(c) == null ? null : c;
    }

    public static boolean callable(String name, Class<?> caller) {
        return resolve(name, caller) != null;
    }

    // CALL name USING ...: each argument is a (buffer, offset) pair. Returns the callee's RETURN-CODE.
    public static int call(String name, Class<?> caller, byte[][] bufs, int[] offs) {
        Class<?> c = resolve(name, caller);
        if (c == null) throw new RuntimeException("COBOL: CALL \"" + name.strip() + "\": program not found");
        try {
            return (Integer) CALL_METHOD.get(c).invoke(null, bufs, offs);
        } catch (java.lang.reflect.InvocationTargetException e) {
            Throwable t = e.getCause();
            if (t instanceof RuntimeException) throw (RuntimeException) t;
            if (t instanceof Error) throw (Error) t;
            throw new RuntimeException(t);
        } catch (IllegalAccessException e) {
            throw new IllegalStateException(e);
        }
    }

    // CANCEL: the next CALL finds the program in its initial state.
    public static void cancel(String name, Class<?> caller) {
        Class<?> c = resolve(name, caller);
        if (c == null) return;
        try {
            c.getMethod("reset").invoke(null);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private static final java.util.Map<String, byte[]> EXTERNALS = new java.util.concurrent.ConcurrentHashMap<>();

    // An EXTERNAL record: one area per name for the whole run, shared by every program that declares it.
    public static byte[] external(String name, int size) {
        byte[] b = EXTERNALS.computeIfAbsent(name, k -> {
            byte[] a = new byte[size];
            Arrays.fill(a, (byte) ' ');
            return a;
        });
        if (b.length != size) {
            throw new IllegalStateException("COBOL: EXTERNAL " + name + " is " + b.length + " bytes in one program and " + size + " in another");
        }
        return b;
    }

    public static byte[] copyBytes(byte[] m, int off, int len) {
        len = byteLen(len);
        return Arrays.copyOfRange(m, off, off + len);
    }

    public static byte[] bytes(String s) {
        return s.getBytes(StandardCharsets.ISO_8859_1);
    }

    public static void display(String s, boolean newline) {
        console().display(s, newline);
    }

    public static String accept() {
        return console().accept();
    }

    // An item longer than an 80-column input record takes the records that follow, while each one read is full.
    public static String accept(int len) {
        Console c = console();
        String s = c.accept();
        StringBuilder sb = new StringBuilder(s);
        while (sb.length() < len && s.length() >= 80) {
            s = c.accept();
            if (s.isEmpty()) break;
            sb.append(s);
        }
        return sb.toString();
    }

    private static String pad(String digits, int len) {
        if (digits.length() >= len) return digits;
        return "0".repeat(len - digits.length()) + digits;
    }
}
