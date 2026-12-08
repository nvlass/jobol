package jobol.rt;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;

// An SD sort file: records are collected in memory and sorted with a stable sort, which also gives
// MERGE its required order for equal keys (inputs are concatenated in USING order).
public final class CobSort {
    private final String name;
    private final int recordSize;
    private final List<byte[]> records = new ArrayList<>();
    private int next;

    public CobSort(String name, int recordSize) {
        this.name = name;
        this.recordSize = recordSize;
    }

    // keys: {offset, length, descending (0/1), numeric (0/1), scale, signed (0/1)} * n, major key first.
    // weights: a COLLATING SEQUENCE for alphanumeric keys (the weight of byte b at index b), or null.
    private static Comparator<byte[]> order(int[] keys, String weights) {
        Comparator<byte[]> c = (a, b) -> 0;
        for (int i = 0; i < keys.length; i += 6) {
            final int off = keys[i], len = keys[i + 1], scale = keys[i + 4];
            final boolean desc = keys[i + 2] == 1, numeric = keys[i + 3] == 1, signed = keys[i + 5] == 1;
            Comparator<byte[]> k = numeric
                ? Comparator.comparing((byte[] r) -> Rt.getNum(r, off, len, scale, signed))
                : weights == null
                    ? (a, b) -> Arrays.compareUnsigned(a, off, off + len, b, off, off + len)
                    : (a, b) -> {
                        for (int j = off; j < off + len; j++) {
                            char x = weights.charAt(a[j] & 0xff), y = weights.charAt(b[j] & 0xff);
                            if (x != y) return x < y ? -1 : 1;
                        }
                        return 0;
                    };
            c = c.thenComparing(desc ? k.reversed() : k);
        }
        return c;
    }

    public void begin() {
        records.clear();
        next = 0;
    }

    public void release(byte[] m, int off) {
        records.add(Arrays.copyOfRange(m, off, off + recordSize));
    }

    public void sort(int[] keys, String weights) {
        records.sort(order(keys, weights));
        next = 0;
    }

    public int returnRecord(byte[] m, int off) {
        if (next >= records.size()) return 10;
        System.arraycopy(records.get(next++), 0, m, off, recordSize);
        return 0;
    }

    public void addFile(CobFile f, String path) {
        CobFile.check(f.open(path, CobFile.INPUT), 30, f.toString(), "SORT/MERGE USING: OPEN");
        byte[] buf = new byte[Math.max(recordSize, f.recordSize())];
        int st;
        while ((st = f.read(buf, 0, CobFile.NEXT, 0, 0)) < 10) {
            byte[] rec = new byte[recordSize];
            System.arraycopy(buf, 0, rec, 0, Math.min(recordSize, f.recordSize()));
            for (int i = f.recordSize(); i < recordSize; i++) rec[i] = ' ';
            records.add(rec);
        }
        if (st != 10) CobFile.check(st, 0, f.toString(), "SORT/MERGE USING: READ");
        f.close();
    }

    public void writeFile(CobFile f, String path) {
        CobFile.check(f.open(path, CobFile.OUTPUT), 30, f.toString(), "SORT/MERGE GIVING: OPEN");
        byte[] buf = new byte[Math.max(recordSize, f.recordSize())];
        int n = Math.min(recordSize, f.recordSize());
        for (byte[] rec : records) {
            Arrays.fill(buf, (byte) ' ');
            System.arraycopy(rec, 0, buf, 0, n);
            CobFile.check(f.write(buf, 0, f.recordSize(), 0, 0, 0), 10, f.toString(), "SORT/MERGE GIVING: WRITE");
        }
        f.close();
    }

    @Override
    public String toString() {
        return name;
    }
}
