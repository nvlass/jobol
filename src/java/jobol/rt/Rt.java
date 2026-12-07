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

    public static BigDecimal num(String lit) {
        return new BigDecimal(lit);
    }

    public static BigDecimal getNum(byte[] m, int off, int len, int scale, boolean signed) {
        char[] d = new char[len];
        boolean neg = false;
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
        if (signed && u.signum() < 0 && nonZero) m[off + len - 1] += 0x40;
    }

    public static String getStr(byte[] m, int off, int len) {
        return new String(m, off, len, StandardCharsets.ISO_8859_1);
    }

    public static void setStr(byte[] m, int off, int len, String s) {
        byte[] b = s.getBytes(StandardCharsets.ISO_8859_1);
        int n = Math.min(len, b.length);
        System.arraycopy(b, 0, m, off, n);
        for (int i = n; i < len; i++) m[off + i] = ' ';
    }

    public static void fill(byte[] m, int off, int len, int b) {
        for (int i = 0; i < len; i++) m[off + i] = (byte) b;
    }

    public static void copyIn(byte[] m, int off, int len, String tpl) {
        byte[] b = tpl.getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(b, 0, m, off, Math.min(len, b.length));
    }

    public static String displayNum(byte[] m, int off, int len, int scale, boolean signed) {
        BigDecimal v = getNum(m, off, len, scale, signed);
        StringBuilder sb = new StringBuilder(len + 2);
        if (signed) sb.append(v.signum() < 0 ? '-' : '+');
        String d = pad(v.unscaledValue().abs().toString(), len);
        if (scale > 0) sb.append(d, 0, len - scale).append('.').append(d, len - scale, len);
        else sb.append(d);
        return sb.toString();
    }

    public static String numToStr(BigDecimal v, int digits) {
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

    public static String edit(BigDecimal v, String mask) {
        return new Editor(v, mask).run();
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
                    while (j < n && (mask.charAt(j) == c || (mask.charAt(j) == ',' && j + 1 < n && mask.charAt(j + 1) == c))) j++;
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
                return String.valueOf(fillCh).repeat(n - count('V') - count('S') - count('P'));
            }
            for (int i = 0; i < n; i++) {
                char c = mask.charAt(i);
                boolean inFloat = i >= fltStart && i < fltEnd;
                if (inFloat && c == flt) {
                    if (i == fltStart) { floatSlot = out.length(); out.append(' '); continue; }
                    char d = ds.charAt(di++);
                    if (!sig && d == '0') { floatSlot = out.length(); out.append(' '); }
                    else { place(); out.append(d); }
                    continue;
                }
                switch (c) {
                    case '9': place(); out.append(ds.charAt(di++)); break;
                    case 'Z': case '*': {
                        char d = ds.charAt(di++);
                        if (!sig && d == '0') out.append(c == '*' ? '*' : ' ');
                        else { place(); out.append(d); }
                        break;
                    }
                    case ',':
                        if (sig) out.append(',');
                        else { if (inFloat) floatSlot = out.length(); out.append(fillCh); }
                        break;
                    case '.': place(); out.append('.'); break;
                    case 'V': place(); break;
                    case 'B': out.append(' '); break;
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

    public static int cmpFig(String a, int fill) {
        for (int i = 0; i < a.length(); i++) {
            char x = a.charAt(i);
            if (x != fill) return x < fill ? -1 : 1;
        }
        return 0;
    }

    public static boolean isNumeric(String s, boolean signed) {
        if (s.isEmpty()) return false;
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            boolean ok = (c >= '0' && c <= '9') || (signed && i == s.length() - 1 && c >= 'p' && c <= 'y');
            if (!ok) return false;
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

    // ---------------------------------------------------------------- CALL

    private static final java.util.Map<String, Class<?>> PROGRAMS = new java.util.concurrent.ConcurrentHashMap<>();

    private static final InheritableThreadLocal<java.util.function.Function<String, Class<?>>> RESOLVER =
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

    // Installs a fallback that finds (e.g. compiles) programs not registered yet, for this thread and
    // the threads it starts. Returns the previous one.
    public static java.util.function.Function<String, Class<?>> setResolver(java.util.function.Function<String, Class<?>> r) {
        java.util.function.Function<String, Class<?>> prev = RESOLVER.get();
        RESOLVER.set(r);
        return prev;
    }

    // Lookup order: registered programs, the resolver, then classes visible to the caller's loader.
    private static Class<?> resolve(String name, Class<?> caller) {
        String cn = className(name);
        Class<?> c = PROGRAMS.get(cn);
        if (c == null && RESOLVER.get() != null) c = RESOLVER.get().apply(cn);
        if (c == null) {
            try {
                c = Class.forName(cn, true, caller.getClassLoader());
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

    public static byte[] copyBytes(byte[] m, int off, int len) {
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

    private static String pad(String digits, int len) {
        if (digits.length() >= len) return digits;
        return "0".repeat(len - digits.length()) + digits;
    }
}
