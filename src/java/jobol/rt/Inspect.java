package jobol.rt;

import java.util.ArrayList;
import java.util.List;

// One INSPECT statement. Operations are added in source order; tally() and replace() then make the
// standard single left-to-right scan: at each position the first operation (in order) that applies
// there wins, and the scan moves past what it matched.
public final class Inspect {
    public static final int CHARACTERS = 0, ALL = 1, LEADING = 2, FIRST = 3;

    private static final class Op {
        int mode, counter, start, end;
        String pattern, by;
        boolean active = true;
    }

    private final String s;
    private final List<Op> ops = new ArrayList<>();

    public Inspect(String s) {
        this.s = s;
    }

    // pattern is null for CHARACTERS; by is null when tallying; before/after are the BEFORE/AFTER
    // INITIAL boundaries, or null.
    public Inspect op(int mode, String pattern, String by, int counter, String before, String after) {
        Op o = new Op();
        o.mode = mode;
        o.pattern = pattern;
        o.by = by;
        o.counter = counter;
        o.start = 0;
        o.end = s.length();
        if (after != null) {
            int i = s.indexOf(after);
            o.start = i < 0 ? s.length() : i + after.length();
        }
        if (before != null) {
            int i = s.indexOf(before, o.start);
            if (i >= 0) o.end = i;
        }
        ops.add(o);
        return this;
    }

    private int matchLength(Op o, int pos) {
        if (pos < o.start || pos >= o.end || !o.active) return 0;
        if (o.mode == CHARACTERS) return 1;
        int n = o.pattern.length();
        if (n == 0 || pos + n > o.end || !s.startsWith(o.pattern, pos)) return 0;
        return n;
    }

    private void scan(boolean replacing, int[] counts, char[] out) {
        int pos = 0;
        while (pos < s.length()) {
            Op hit = null;
            int len = 0;
            for (Op o : ops) {
                if ((o.by != null) != replacing) continue;
                len = matchLength(o, pos);
                if (len > 0) { hit = o; break; }
            }
            for (Op o : ops) {
                if (o != hit && o.mode == LEADING && pos >= o.start && pos < o.end) o.active = false;
            }
            if (hit == null) { pos++; continue; }
            if (replacing) {
                String by = hit.by;
                for (int i = 0; i < len; i++) out[pos + i] = by.length() == 1 ? by.charAt(0) : i < by.length() ? by.charAt(i) : ' ';
                if (hit.mode == FIRST) hit.active = false;
            } else {
                counts[hit.counter]++;
            }
            pos += len;
        }
    }

    public int[] tally(int counters) {
        int[] counts = new int[counters];
        scan(false, counts, null);
        for (Op o : ops) o.active = true;
        return counts;
    }

    public String replace() {
        char[] out = s.toCharArray();
        scan(true, null, out);
        return new String(out);
    }

    public static String convert(String s, String from, String to, String before, String after) {
        int start = 0, end = s.length();
        if (after != null) {
            int i = s.indexOf(after);
            start = i < 0 ? s.length() : i + after.length();
        }
        if (before != null) {
            int i = s.indexOf(before, start);
            if (i >= 0) end = i;
        }
        char[] out = s.toCharArray();
        for (int p = start; p < end; p++) {
            int k = from.indexOf(out[p]);
            if (k >= 0) out[p] = to.length() == 1 ? to.charAt(0) : k < to.length() ? to.charAt(k) : out[p];
        }
        return new String(out);
    }
}
