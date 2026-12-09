package jobol.rt;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.ByteArrayOutputStream;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.RandomAccessFile;
import java.nio.file.AccessDeniedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

// COBOL files. Every operation returns a file-status code as an int (0 = "00", 10 = "10" end of
// file, 23 = record not found, 35 = file not found, ...).
//
// On disk: LINE SEQUENTIAL is text; SEQUENTIAL is fixed-length records back to back; RELATIVE and
// INDEXED are fixed slots of one flag byte ('Y' = live) plus the record. Relative record n is slot n-1.
// A file with RECORD IS VARYING also keeps each record's length, as 4 bytes before it (after the flag).
// Indexes are rebuilt in memory on OPEN: one sorted map per key, key bytes compared unsigned.
public final class CobFile {
    public static final int INPUT = 1, OUTPUT = 2, EXTEND = 3, IO = 4;
    public static final int LINE = 0, SEQUENTIAL = 1, RELATIVE = 2, INDEXED = 3;
    public static final int ACC_SEQUENTIAL = 0, ACC_RANDOM = 1, ACC_DYNAMIC = 2;
    public static final int NEXT = 0, BY_KEY = 1;
    public static final int START_EQ = 0, START_GT = 1, START_GE = 2;

    private static final byte LIVE = 'Y', DELETED = 'D';

    private final String name;
    private final int org;
    private final int access;
    private final boolean optional;
    private final int recordSize;
    private final int[][] keys;

    private int mode = 0;
    private int lastOpenMode = 0;
    private boolean missing;
    private boolean atEnd;
    private boolean canRewrite;
    private long lastSlot = -1;

    private InputStream in;
    private OutputStream out;
    private final ByteArrayOutputStream line = new ByteArrayOutputStream();

    private RandomAccessFile raf;
    private long seqPos;
    private long nextWrite;

    private List<TreeMap<Key, List<Long>>> index;
    private int keyOfReference;
    private Key lastKey;
    private int lastDup;
    private Key startKey;
    private boolean startInclusive;

    private int minSize = -1;
    private int lastLength;

    private boolean locked;

    private int[] linageNext;
    private int pageLines, footing, top, bottom, linageCounter;
    private boolean endOfPage;

    // keys: {offset in record, length, duplicates allowed (0/1)} * n, primary key first.
    public CobFile(String name, int org, int access, boolean optional, int recordSize, int[] keys) {
        this.name = name;
        this.org = org;
        this.access = access;
        this.optional = optional;
        this.recordSize = recordSize;
        this.keys = new int[keys.length / 3][];
        for (int i = 0; i < this.keys.length; i++) {
            this.keys[i] = new int[] {keys[3 * i], keys[3 * i + 1], keys[3 * i + 2]};
        }
    }

    // RECORD IS VARYING: records are minSize to recordSize bytes long, and each keeps its length.
    public void varying(int min) {
        this.minSize = Math.max(0, min);
    }

    // The length of the record the last successful READ returned.
    public int lastLength() {
        return lastLength;
    }

    // LINAGE: the values the next page uses (data names are read again at OPEN and for each new page).
    // footing 0 means no FOOTING phrase.
    public void linage(int lines, int footing, int top, int bottom) {
        linageNext = new int[] {lines, footing, top, bottom};
    }

    public int linageCounter() {
        return linageCounter;
    }

    // Whether the last WRITE reached the footing area or overflowed the page.
    public boolean endOfPage() {
        return endOfPage;
    }

    // CLOSE WITH LOCK: the file cannot be opened again in this run.
    public void lock() {
        if (mode == 0) locked = true;
    }

    // ------------------------------------------------------------------ open / close

    public int open(String path, int openMode) {
        lastOpenMode = openMode;
        if (mode != 0) return 41;
        if (locked) return 38;
        Path p = Paths.get(path.trim());
        boolean exists = Files.exists(p);
        int status = 0;
        missing = false;
        try {
            if (!exists && openMode != OUTPUT) {
                if (!optional) return 35;
                status = 5;
                if (openMode == INPUT) missing = true;
            }
            if (org == LINE) {
                switch (openMode) {
                    case INPUT:
                        if (!missing) in = new BufferedInputStream(Files.newInputStream(p));
                        break;
                    case OUTPUT:
                        out = new BufferedOutputStream(Files.newOutputStream(p));
                        break;
                    case EXTEND:
                        out = new BufferedOutputStream(Files.newOutputStream(p, StandardOpenOption.CREATE, StandardOpenOption.APPEND));
                        break;
                    default:
                        return 37;
                }
            } else if (!missing) {
                raf = new RandomAccessFile(p.toFile(), openMode == INPUT ? "r" : "rw");
                if (openMode == OUTPUT) raf.setLength(0);
                nextWrite = openMode == EXTEND ? slotCount() : 0;
                if (org == INDEXED) buildIndex();
            }
        } catch (AccessDeniedException | FileNotFoundException e) {
            return 37;
        } catch (IOException e) {
            return 30;
        }
        mode = openMode;
        atEnd = false;
        canRewrite = false;
        lastSlot = -1;
        seqPos = 0;
        keyOfReference = 0;
        lastKey = null;
        startKey = null;
        if (linageNext != null && openMode != INPUT) {
            try {
                startPage();
            } catch (IOException e) {
                return 30;
            }
        }
        return status;
    }

    public int close() {
        if (mode == 0) return 42;
        mode = 0;
        try {
            if (in != null) in.close();
            if (out != null) out.close();
            if (raf != null) raf.close();
            return 0;
        } catch (IOException e) {
            return 30;
        } finally {
            in = null;
            out = null;
            raf = null;
            index = null;
        }
    }

    // CLOSE REEL / UNIT on a file that is not on reels: no effect but status 07.
    public int closeReel() {
        return mode == 0 ? 42 : 7;
    }

    // CLOSE WITH NO REWIND on a file that is not on a reel: closes it, with status 07.
    public int closeNoRewind() {
        int status = close();
        return status == 0 ? 7 : status;
    }

    private static final Map<String, CobFile> SHARED = new java.util.concurrent.ConcurrentHashMap<>();

    // An EXTERNAL file: one file connector per name for the whole run, shared by every program that declares it.
    public static CobFile shared(CobFile fresh, String name) {
        return SHARED.computeIfAbsent(name, k -> fresh);
    }

    // The end of the run closes the shared files; a program's own CANCEL or reset leaves them open.
    public static void closeShared() {
        for (CobFile f : SHARED.values()) f.closeQuietly();
    }

    public void closeQuietly() {
        if (mode != 0) close();
    }

    // ------------------------------------------------------------------ read

    // how: NEXT (sequential) or BY_KEY (random: relKey for RELATIVE, key keyIdx taken from the record for INDEXED)
    public int read(byte[] m, int off, int how, int keyIdx, int relKey) {
        if (mode != INPUT && mode != IO) return 47;
        canRewrite = false;
        if (missing) {
            if (how == BY_KEY) return 23;
            if (atEnd) return 46;
            atEnd = true;
            return 10;
        }
        try {
            int status;
            if (org == LINE) status = readLine(m, off);
            else if (org == SEQUENTIAL) status = readSequential(m, off);
            else if (org == RELATIVE) status = how == NEXT ? readRelativeNext(m, off) : readRelativeKey(m, off, relKey);
            else status = how == NEXT ? readIndexedNext(m, off) : readIndexedKey(m, off, keyIdx);
            canRewrite = status < 10;
            return status;
        } catch (IOException e) {
            return 30;
        }
    }

    private int readLine(byte[] m, int off) throws IOException {
        if (atEnd) return 46;
        line.reset();
        int c;
        while ((c = in.read()) != -1 && c != '\n') line.write(c);
        if (c == -1 && line.size() == 0) { atEnd = true; return 10; }
        byte[] b = line.toByteArray();
        int n = b.length;
        if (n > 0 && b[n - 1] == '\r') n--;
        int k = Math.min(n, recordSize);
        lastLength = k;
        System.arraycopy(b, 0, m, off, k);
        for (int i = k; i < recordSize; i++) m[off + i] = ' ';
        return n > recordSize ? 6 : 0;
    }

    private int readSequential(byte[] m, int off) throws IOException {
        if (atEnd) return 46;
        if (seqPos >= slotCount()) { atEnd = true; return 10; }
        readSlot(seqPos, m, off);
        lastSlot = seqPos++;
        return 0;
    }

    // The largest record number the RELATIVE KEY item can hold: a sequential READ beyond it is status 14.
    private long relKeyMax = Long.MAX_VALUE;

    public void relativeKeyMax(int max) {
        relKeyMax = max;
    }

    private int readRelativeNext(byte[] m, int off) throws IOException {
        if (atEnd) return 46;
        long n = slotCount();
        for (long s = seqPos; s < n; s++) {
            if (readSlot(s, m, off)) {
                if (s + 1 > relKeyMax) return 14;
                lastSlot = s;
                seqPos = s + 1;
                return 0;
            }
        }
        atEnd = true;
        return 10;
    }

    private int readRelativeKey(byte[] m, int off, int relKey) throws IOException {
        long s = relKey - 1L;
        if (s < 0 || s >= slotCount() || !readSlot(s, m, off)) return 23;
        lastSlot = s;
        seqPos = s + 1;
        atEnd = false;
        return 0;
    }

    private int readIndexedKey(byte[] m, int off, int k) throws IOException {
        Key key = keyOf(m, off, k);
        List<Long> slots = index.get(k).get(key);
        if (slots == null) return 23;
        long s = slots.get(0);
        readSlot(s, m, off);
        lastSlot = s;
        keyOfReference = k;
        lastKey = key;
        lastDup = 0;
        startKey = null;
        atEnd = false;
        return 0;
    }

    private int readIndexedNext(byte[] m, int off) throws IOException {
        if (atEnd) return 46;
        TreeMap<Key, List<Long>> t = index.get(keyOfReference);
        Key k;
        List<Long> slots;
        int dup = 0;
        List<Long> current = lastKey == null ? null : t.get(lastKey);
        if (current != null && lastDup + 1 < current.size()) {
            k = lastKey;
            slots = current;
            dup = lastDup + 1;
        } else {
            Map.Entry<Key, List<Long>> e;
            if (lastKey != null) e = t.higherEntry(lastKey);
            else if (startKey != null) e = startInclusive ? t.ceilingEntry(startKey) : t.higherEntry(startKey);
            else e = t.firstEntry();
            if (e == null) { atEnd = true; return 10; }
            k = e.getKey();
            slots = e.getValue();
        }
        long s = slots.get(dup);
        readSlot(s, m, off);
        lastSlot = s;
        lastKey = k;
        lastDup = dup;
        return 0;
    }

    // ------------------------------------------------------------------ start

    // keyLen < the key's length starts on a leading part of the key (a partial key).
    public int start(byte[] m, int off, int op, int keyIdx, int keyLen, int relKey) {
        if (mode != INPUT && mode != IO) return 47;
        canRewrite = false;
        atEnd = false;
        if (missing) return 23;
        try {
            if (org == RELATIVE) {
                long n = slotCount();
                long from = op == START_GT ? relKey : relKey - 1L;
                for (long s = Math.max(0, from); s < n; s++) {
                    if (isLive(s)) {
                        if (op == START_EQ && s != relKey - 1L) return 23;
                        seqPos = s;
                        return 0;
                    }
                    if (op == START_EQ) return 23;
                }
                return 23;
            }
            if (org != INDEXED) return 30;
            int full = keys[keyIdx][1], len = Math.min(keyLen, full);
            byte[] lo = new byte[full], hi = new byte[full];
            System.arraycopy(m, off + keys[keyIdx][0], lo, 0, len);
            System.arraycopy(lo, 0, hi, 0, len);
            Arrays.fill(hi, len, full, (byte) 0xFF);
            TreeMap<Key, List<Long>> t = index.get(keyIdx);
            Key found = op == START_GT ? t.higherKey(new Key(hi)) : t.ceilingKey(new Key(lo));
            if (found == null) return 23;
            if (op == START_EQ && !Arrays.equals(found.b, 0, len, lo, 0, len)) return 23;
            keyOfReference = keyIdx;
            lastKey = null;
            startKey = found;
            startInclusive = true;
            return 0;
        } catch (IOException e) {
            return 30;
        }
    }

    // ------------------------------------------------------------------ write / rewrite / delete

    // advancing (LINE SEQUENTIAL only): 0 = none, 1 = BEFORE, 2 = AFTER; lines < 0 means PAGE.
    public int write(byte[] m, int off, int len, int advancing, int lines, int relKey) {
        boolean keyed = org == RELATIVE || org == INDEXED;
        boolean ok = mode == OUTPUT || mode == EXTEND || (keyed && mode == IO && access != ACC_SEQUENTIAL);
        if (!ok) return 48;
        canRewrite = false;
        if (org != LINE && badLength(len)) return 44;
        try {
            switch (org) {
                case LINE: {
                    int end = len;
                    while (end > 0 && m[off + end - 1] == ' ') end--;
                    if (linageNext != null) return writeLinage(m, off, end, advancing, lines);
                    if (advancing == 2) feed(lines, true);
                    out.write(m, off, end);
                    if (advancing == 1) feed(lines, false);
                    else out.write('\n');
                    return 0;
                }
                case SEQUENTIAL:
                    if (linageNext != null) return writeLinage(m, off, len, advancing, lines);
                    writeSlot(slotCount(), m, off, LIVE, len);
                    return 0;
                case RELATIVE: {
                    long s;
                    if (access == ACC_SEQUENTIAL) s = nextWrite;
                    else {
                        s = relKey - 1L;
                        if (s < 0) return 24;
                        if (s < slotCount() && isLive(s)) return 22;
                    }
                    writeSlot(s, m, off, LIVE, len);
                    lastSlot = s;
                    nextWrite = s + 1;
                    return 0;
                }
                default: {
                    // Sequential access writes in ascending prime-key order: a key not above the highest is 21.
                    if (access == ACC_SEQUENTIAL && !index.get(0).isEmpty()
                            && keyOf(m, off, 0).compareTo(index.get(0).lastKey()) <= 0) return 21;
                    int status = 0;
                    for (int k = 0; k < keys.length; k++) {
                        if (index.get(k).containsKey(keyOf(m, off, k))) {
                            if (keys[k][2] == 0) return 22;
                            status = 2;
                        }
                    }
                    long s = slotCount();
                    writeSlot(s, m, off, LIVE, len);
                    addToIndex(s, m, off);
                    lastSlot = s;
                    return status;
                }
            }
        } catch (IOException e) {
            return 30;
        }
    }

    // A LINE file gets the blank lines that position each record on its page; a record file only
    // keeps LINAGE-COUNTER. Without ADVANCING a WRITE advances one line after the record.
    private int writeLinage(byte[] m, int off, int len, int advancing, int lines) throws IOException {
        boolean after = advancing == 2;
        endOfPage = false;
        if (lines < 0) {
            if (!after) record(m, off, len);
            newPage();
            if (after) record(m, off, len);
            return 0;
        }
        int n = advancing == 0 ? 1 : lines;
        if (linageCounter + n > pageLines) {
            if (!after) record(m, off, len);
            newPage();
            if (after) record(m, off, len);
            endOfPage = true;
            return 0;
        }
        if (after) { blank(n - 1); record(m, off, len); }
        else { record(m, off, len); blank(n - 1); }
        linageCounter += n;
        endOfPage = footing > 0 && linageCounter >= footing;
        return 0;
    }

    private void record(byte[] m, int off, int len) throws IOException {
        if (org == LINE) { out.write(m, off, len); out.write('\n'); }
        else writeSlot(slotCount(), m, off, LIVE, len);
    }

    private void blank(int n) throws IOException {
        if (org == LINE) for (int i = 0; i < n; i++) out.write('\n');
    }

    private void newPage() throws IOException {
        blank(pageLines - linageCounter + bottom);
        startPage();
    }

    private void startPage() throws IOException {
        pageLines = Math.max(1, linageNext[0]);
        footing = linageNext[1] > 0 && linageNext[1] <= pageLines ? linageNext[1] : 0;
        top = Math.max(0, linageNext[2]);
        bottom = Math.max(0, linageNext[3]);
        blank(top);
        linageCounter = 1;
    }

    private void feed(int lines, boolean before) throws IOException {
        if (lines < 0) { if (!before) out.write('\n'); out.write('\f'); return; }
        for (int i = before ? 1 : 0; i < lines; i++) out.write('\n');
    }

    public int rewrite(byte[] m, int off, int len, int relKey) {
        if (mode != IO) return 49;
        boolean afterRead = canRewrite;
        canRewrite = false;
        if (badLength(len)) return 44;
        try {
            switch (org) {
                case SEQUENTIAL:
                    if (!afterRead) return 43;
                    if (minSize >= 0 && len != lastLength) return 44;
                    writeSlot(lastSlot, m, off, LIVE, len);
                    return 0;
                case RELATIVE: {
                    long s = access == ACC_SEQUENTIAL ? (afterRead ? lastSlot : -1) : relKey - 1L;
                    if (access == ACC_SEQUENTIAL && !afterRead) return 43;
                    if (s < 0 || s >= slotCount() || !isLive(s)) return 23;
                    writeSlot(s, m, off, LIVE, len);
                    return 0;
                }
                case INDEXED: {
                    List<Long> slots = index.get(0).get(keyOf(m, off, 0));
                    if (access == ACC_SEQUENTIAL) {
                        if (!afterRead) return 43;
                        if (slots == null || slots.get(0) != lastSlot) return 21;
                    }
                    if (slots == null) return 23;
                    long s = slots.get(0);
                    byte[] old = new byte[recordSize];
                    readSlot(s, old, 0);
                    for (int k = 1; k < keys.length; k++) {
                        List<Long> other = index.get(k).get(keyOf(m, off, k));
                        if (keys[k][2] == 0 && other != null && !(other.size() == 1 && other.get(0) == s)) return 22;
                    }
                    removeFromIndex(s, old, 0);
                    writeSlot(s, m, off, LIVE, len);
                    addToIndex(s, m, off);
                    return 0;
                }
                default:
                    return 30;
            }
        } catch (IOException e) {
            return 30;
        }
    }

    public int delete(byte[] m, int off, int relKey) {
        if (mode != IO) return 49;
        boolean afterRead = canRewrite;
        canRewrite = false;
        try {
            long s;
            if (access == ACC_SEQUENTIAL) {
                if (!afterRead) return 43;
                s = lastSlot;
            } else if (org == RELATIVE) {
                s = relKey - 1L;
            } else {
                List<Long> slots = index.get(0).get(keyOf(m, off, 0));
                if (slots == null) return 23;
                s = slots.get(0);
            }
            if (s < 0 || s >= slotCount() || !isLive(s)) return 23;
            if (org == INDEXED) {
                byte[] old = new byte[recordSize];
                readSlot(s, old, 0);
                removeFromIndex(s, old, 0);
            }
            raf.seek(s * slotSize());
            raf.write(DELETED);
            return 0;
        } catch (IOException e) {
            return 30;
        }
    }

    // ------------------------------------------------------------------ helpers

    public int recordSize() {
        return recordSize;
    }

    public int lastRecordNumber() {
        return (int) (lastSlot + 1);
    }

    public int lastOpenMode() {
        return mode != 0 ? mode : lastOpenMode;
    }

    private int slotSize() {
        return (org == SEQUENTIAL ? 0 : 1) + (minSize >= 0 ? 4 : 0) + recordSize;
    }

    private long slotCount() throws IOException {
        return raf.length() / slotSize();
    }

    private boolean isLive(long s) throws IOException {
        raf.seek(s * slotSize());
        return raf.read() == LIVE;
    }

    private boolean badLength(int len) {
        return minSize >= 0 && (len < minSize || len > recordSize);
    }

    private boolean readSlot(long s, byte[] m, int off) throws IOException {
        raf.seek(s * slotSize());
        if (org != SEQUENTIAL && raf.read() != LIVE) return false;
        lastLength = minSize >= 0 ? raf.readInt() : recordSize;
        raf.readFully(m, off, recordSize);
        return true;
    }

    private void writeSlot(long s, byte[] m, int off, byte flag, int len) throws IOException {
        raf.seek(s * slotSize());
        if (org != SEQUENTIAL) raf.write(flag);
        if (minSize >= 0) raf.writeInt(Math.min(len, recordSize));
        raf.write(m, off, recordSize);
    }

    private Key keyOf(byte[] m, int off, int k) {
        return new Key(Arrays.copyOfRange(m, off + keys[k][0], off + keys[k][0] + keys[k][1]));
    }

    private void buildIndex() throws IOException {
        index = new ArrayList<>();
        for (int k = 0; k < keys.length; k++) index.add(new TreeMap<>());
        byte[] rec = new byte[recordSize];
        long n = slotCount();
        for (long s = 0; s < n; s++) {
            if (readSlot(s, rec, 0)) addToIndex(s, rec, 0);
        }
    }

    private void addToIndex(long s, byte[] m, int off) {
        for (int k = 0; k < keys.length; k++) {
            index.get(k).computeIfAbsent(keyOf(m, off, k), x -> new ArrayList<>()).add(s);
        }
    }

    private void removeFromIndex(long s, byte[] m, int off) {
        for (int k = 0; k < keys.length; k++) {
            Key key = keyOf(m, off, k);
            List<Long> slots = index.get(k).get(key);
            if (slots == null) continue;
            slots.remove(Long.valueOf(s));
            if (slots.isEmpty()) index.get(k).remove(key);
        }
    }

    private static final class Key implements Comparable<Key> {
        final byte[] b;

        Key(byte[] b) { this.b = b; }

        @Override public int compareTo(Key o) { return Arrays.compareUnsigned(b, o.b); }
        @Override public boolean equals(Object o) { return o instanceof Key && Arrays.equals(b, ((Key) o).b); }
        @Override public int hashCode() { return Arrays.hashCode(b); }
    }

    public static String statusStr(int status) {
        return status < 10 ? "0" + status : Integer.toString(status);
    }

    public static void check(int status, int threshold, String file, String op) {
        if (status >= threshold) {
            throw new IllegalStateException("COBOL: " + op + " " + file + " failed with file status " + statusStr(status));
        }
    }

    // ASSIGN TO external-name: DD_name / dd_name / name environment variables, else the name itself.
    public static String external(String name) {
        for (String k : new String[] {"DD_" + name, "dd_" + name, name}) {
            String v = System.getenv(k);
            if (v != null && !v.isEmpty()) return v;
        }
        return name;
    }

    @Override
    public String toString() {
        return name;
    }
}
