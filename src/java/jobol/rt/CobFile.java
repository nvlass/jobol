package jobol.rt;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.nio.file.AccessDeniedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardOpenOption;

// Sequential files. Every operation returns a COBOL file-status code as an int
// (0 = "00", 10 = "10" end of file, 35 = file not found, ...).
public final class CobFile {
    public static final int INPUT = 1, OUTPUT = 2, EXTEND = 3;

    private final String name;
    private final boolean lineSequential;
    private final boolean optional;
    private final int recordSize;

    private int mode = 0;
    private InputStream in;
    private OutputStream out;
    private boolean atEnd;
    private final ByteArrayOutputStream line = new ByteArrayOutputStream();

    public CobFile(String name, boolean lineSequential, boolean optional, int recordSize) {
        this.name = name;
        this.lineSequential = lineSequential;
        this.optional = optional;
        this.recordSize = recordSize;
    }

    public int open(String path, int openMode) {
        if (mode != 0) return 41;
        Path p = Paths.get(path.trim());
        int status = 0;
        try {
            switch (openMode) {
                case INPUT:
                    if (Files.exists(p)) in = new BufferedInputStream(Files.newInputStream(p));
                    else if (optional) { in = null; status = 5; }
                    else return 35;
                    break;
                case OUTPUT:
                    out = new BufferedOutputStream(Files.newOutputStream(p));
                    break;
                case EXTEND:
                    if (!Files.exists(p)) {
                        if (!optional) return 35;
                        status = 5;
                    }
                    out = new BufferedOutputStream(Files.newOutputStream(p, StandardOpenOption.CREATE, StandardOpenOption.APPEND));
                    break;
                default:
                    return 37;
            }
        } catch (AccessDeniedException e) {
            return 37;
        } catch (IOException e) {
            return 30;
        }
        mode = openMode;
        atEnd = false;
        return status;
    }

    public int read(byte[] m, int off) {
        if (mode != INPUT) return 47;
        if (atEnd) return 46;
        if (in == null) { atEnd = true; return 10; }
        try {
            if (lineSequential) {
                line.reset();
                int c;
                while ((c = in.read()) != -1 && c != '\n') line.write(c);
                if (c == -1 && line.size() == 0) { atEnd = true; return 10; }
                byte[] b = line.toByteArray();
                int n = b.length;
                if (n > 0 && b[n - 1] == '\r') n--;
                int k = Math.min(n, recordSize);
                System.arraycopy(b, 0, m, off, k);
                for (int i = k; i < recordSize; i++) m[off + i] = ' ';
                return n > recordSize ? 6 : 0;
            }
            int n = in.readNBytes(m, off, recordSize);
            if (n == 0) { atEnd = true; return 10; }
            for (int i = n; i < recordSize; i++) m[off + i] = ' ';
            return n < recordSize ? 4 : 0;
        } catch (IOException e) {
            return 30;
        }
    }

    // advancing: 0 = none, 1 = BEFORE, 2 = AFTER; lines < 0 means PAGE.
    public int write(byte[] m, int off, int len, int advancing, int lines) {
        if (mode != OUTPUT && mode != EXTEND) return 48;
        try {
            if (!lineSequential) {
                out.write(m, off, recordSize);
                return 0;
            }
            int end = len;
            while (end > 0 && m[off + end - 1] == ' ') end--;
            if (advancing == 2) feed(lines, true);
            out.write(m, off, end);
            if (advancing == 1) feed(lines, false);
            else out.write('\n');
            return 0;
        } catch (IOException e) {
            return 30;
        }
    }

    private void feed(int lines, boolean before) throws IOException {
        if (lines < 0) { if (!before) out.write('\n'); out.write('\f'); return; }
        for (int i = before ? 1 : 0; i < lines; i++) out.write('\n');
    }

    public int close() {
        if (mode == 0) return 42;
        mode = 0;
        try {
            if (in != null) in.close();
            if (out != null) out.close();
            return 0;
        } catch (IOException e) {
            return 30;
        } finally {
            in = null;
            out = null;
        }
    }

    public void closeQuietly() {
        if (mode != 0) close();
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
