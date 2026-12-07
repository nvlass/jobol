package jobol.rt;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

// A compiled jobol program seen from Java. Storage persists between run() calls (like a COBOL
// subprogram); reset() restores the initial VALUEs. Fields are addressed by their COBOL names:
// groups are Maps, OCCURS items Lists, numeric items BigDecimals, everything else Strings.
public final class Program {
    private final Class<?> cls;
    private final Method run;
    private final Method reset;
    private final Field ws;
    private final Node root;

    private static final class Node {
        String name;
        int offset, size, scale, occurs, spec;
        char kind;
        boolean signed;
        String mask;
        final List<Node> children = new ArrayList<>();
    }

    private Program(Class<?> cls) throws ReflectiveOperationException {
        this.cls = cls;
        this.run = cls.getMethod("run");
        this.reset = cls.getMethod("reset");
        this.ws = cls.getField("WS");
        this.root = parse((String) cls.getField("FIELDS").get(null));
    }

    public static Program of(Class<?> cls) {
        try {
            return new Program(cls);
        } catch (ReflectiveOperationException e) {
            throw new IllegalArgumentException(cls.getName() + " is not a jobol program", e);
        }
    }

    public Class<?> programClass() {
        return cls;
    }

    public void run() {
        invoke(run);
    }

    public void run(Map<String, ?> values) {
        set(values);
        run();
    }

    public void reset() {
        invoke(reset);
    }

    public Map<String, Object> fields() {
        return fields(false);
    }

    // raw = true keeps alphanumeric values exactly as stored, trailing spaces included.
    public Map<String, Object> fields(boolean raw) {
        return readGroup(root, 0, raw);
    }

    // Moves each value into the named field, with COBOL MOVE rules (truncation, padding, editing).
    public void set(Map<String, ?> values) {
        writeGroup(root, 0, values, "");
    }

    @Override
    public String toString() {
        return "COBOL program " + cls.getName();
    }

    private void invoke(Method m) {
        try {
            m.invoke(null);
        } catch (InvocationTargetException e) {
            Throwable t = e.getCause();
            if (t instanceof RuntimeException) throw (RuntimeException) t;
            if (t instanceof Error) throw (Error) t;
            throw new RuntimeException(t);
        } catch (IllegalAccessException e) {
            throw new IllegalStateException(e);
        }
    }

    private byte[] mem() {
        try {
            return (byte[]) ws.get(null);
        } catch (IllegalAccessException e) {
            throw new IllegalStateException(e);
        }
    }

    // FIELDS: one line per item in tree order: depth, name, offset, size (bytes), kind (g/n/x/e), scale,
    // signed (0/1), occurs (0 = none), edit mask, numeric length spec (see Rt.byteLen); tab separated.
    private static Node parse(String fields) {
        Node top = new Node();
        top.kind = 'g';
        Deque<Node> stack = new ArrayDeque<>();
        Deque<Integer> depths = new ArrayDeque<>();
        stack.push(top);
        depths.push(-1);
        for (String line : fields.split("\n")) {
            if (line.isEmpty()) continue;
            String[] f = line.split("\t", -1);
            int depth = Integer.parseInt(f[0]);
            Node n = new Node();
            n.name = f[1];
            n.offset = Integer.parseInt(f[2]);
            n.size = Integer.parseInt(f[3]);
            n.kind = f[4].charAt(0);
            n.scale = Integer.parseInt(f[5]);
            n.signed = f[6].equals("1");
            n.occurs = Integer.parseInt(f[7]);
            n.mask = f[8];
            n.spec = f.length > 9 ? Integer.parseInt(f[9]) : n.size;
            while (depths.peek() >= depth) { stack.pop(); depths.pop(); }
            stack.peek().children.add(n);
            stack.push(n);
            depths.push(depth);
        }
        return top;
    }

    private Map<String, Object> readGroup(Node g, int delta, boolean raw) {
        Map<String, Object> out = new LinkedHashMap<>();
        for (Node c : g.children) {
            if (c.name.isEmpty()) continue;
            if (c.occurs > 0) {
                List<Object> items = new ArrayList<>(c.occurs);
                for (int i = 0; i < c.occurs; i++) items.add(readOne(c, delta + i * c.size, raw));
                out.put(c.name, items);
            } else {
                out.put(c.name, readOne(c, delta, raw));
            }
        }
        return out;
    }

    private Object readOne(Node n, int delta, boolean raw) {
        byte[] m = mem();
        switch (n.kind) {
            case 'g': return readGroup(n, delta, raw);
            case 'n': return Rt.getNum(m, n.offset + delta, n.spec, n.scale, n.signed);
            default: {
                String s = Rt.getStr(m, n.offset + delta, n.size);
                return raw ? s : s.stripTrailing();
            }
        }
    }

    private void writeGroup(Node g, int delta, Map<String, ?> values, String path) {
        for (Map.Entry<String, ?> e : values.entrySet()) {
            Node c = null;
            for (Node k : g.children) if (k.name.equals(e.getKey())) { c = k; break; }
            if (c == null) throw new IllegalArgumentException("No field " + e.getKey() + (path.isEmpty() ? "" : " in " + path));
            String here = path.isEmpty() ? c.name : path + "." + c.name;
            Object v = e.getValue();
            if (c.occurs > 0) {
                if (!(v instanceof List)) throw new IllegalArgumentException(here + " has OCCURS " + c.occurs + " and needs a list");
                List<?> items = (List<?>) v;
                if (items.size() > c.occurs) throw new IllegalArgumentException(here + " has only " + c.occurs + " occurrences");
                for (int i = 0; i < items.size(); i++) writeOne(c, delta + i * c.size, items.get(i), here + "[" + i + "]");
            } else {
                writeOne(c, delta, v, here);
            }
        }
    }

    @SuppressWarnings("unchecked")
    private void writeOne(Node n, int delta, Object v, String path) {
        byte[] m = mem();
        int off = n.offset + delta;
        switch (n.kind) {
            case 'g':
                if (v instanceof Map) writeGroup(n, delta, (Map<String, ?>) v, path);
                else Rt.setStr(m, off, n.size, String.valueOf(v));
                break;
            case 'n':
                Rt.setNum(m, off, n.spec, decimal(v, path), n.scale, n.signed, false);
                break;
            case 'e':
                if (v instanceof Number) Rt.setEdited(m, off, n.size, decimal(v, path), n.mask);
                else Rt.setStr(m, off, n.size, String.valueOf(v));
                break;
            default:
                Rt.setStr(m, off, n.size, String.valueOf(v));
        }
    }

    private static BigDecimal decimal(Object v, String path) {
        if (v instanceof BigDecimal) return (BigDecimal) v;
        if (v instanceof BigInteger) return new BigDecimal((BigInteger) v);
        if (v instanceof Long || v instanceof Integer || v instanceof Short || v instanceof Byte) {
            return BigDecimal.valueOf(((Number) v).longValue());
        }
        if (v instanceof String) return Rt.strToNum((String) v);
        if (v instanceof Number) {
            try {
                return new BigDecimal(v.toString());
            } catch (NumberFormatException e) {
                return BigDecimal.valueOf(((Number) v).doubleValue());
            }
        }
        throw new IllegalArgumentException(path + " is numeric; cannot store " + v);
    }
}
