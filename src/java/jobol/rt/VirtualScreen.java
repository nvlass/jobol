package jobol.rt;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

// An in-memory character screen (24x80 by default). DISPLAY writes into the grid, ACCEPT takes its
// answers from the input console and echoes them into the grid. Each time input is requested the
// screen is snapshotted, so a run leaves behind every screen the user would have seen.
public final class VirtualScreen implements Console {
    private final char[][] grid;
    private int row, col;
    private Console input;
    private final List<String> snapshots = new ArrayList<>();

    public VirtualScreen() {
        this(24, 80);
    }

    public VirtualScreen(int lines, int cols) {
        grid = new char[lines][cols];
        clear();
    }

    public VirtualScreen setInput(Console input) {
        this.input = input;
        return this;
    }

    public synchronized String text() {
        List<String> lines = new ArrayList<>();
        for (char[] line : grid) lines.add(new String(line).stripTrailing());
        while (!lines.isEmpty() && lines.get(lines.size() - 1).isEmpty()) lines.remove(lines.size() - 1);
        return String.join("\n", lines);
    }

    public synchronized List<String> snapshots() {
        return new ArrayList<>(snapshots);
    }

    @Override
    public String toString() {
        return text();
    }

    private void clear() {
        for (char[] line : grid) Arrays.fill(line, ' ');
        row = col = 0;
    }

    private void newline() {
        col = 0;
        if (++row >= grid.length) {
            System.arraycopy(grid, 1, grid, 0, grid.length - 1);
            grid[grid.length - 1] = new char[grid[0].length];
            Arrays.fill(grid[grid.length - 1], ' ');
            row = grid.length - 1;
        }
    }

    private void put(String s) {
        for (int i = 0; i < s.length(); i++) {
            if (col >= grid[0].length) newline();
            grid[row][col++] = s.charAt(i);
        }
    }

    private void moveTo(int line, int c, int attrs) {
        if ((attrs & BLANK_SCREEN) != 0) clear();
        if (line > 0) row = Math.min(line, grid.length) - 1;
        if (line > 0 || c > 0) col = Math.min(Math.max(c, 1), grid[0].length) - 1;
        if ((attrs & BLANK_LINE) != 0) Arrays.fill(grid[row], ' ');
        if ((attrs & (ERASE_EOL | ERASE_EOS)) != 0) Arrays.fill(grid[row], col, grid[0].length, ' ');
        if ((attrs & ERASE_EOS) != 0) for (int r = row + 1; r < grid.length; r++) Arrays.fill(grid[r], ' ');
    }

    private String read() {
        snapshots.add(text());
        return input == null ? "" : input.accept();
    }

    public synchronized void display(String s, boolean newline) {
        put(s);
        if (newline) newline();
    }

    public synchronized String accept() {
        String s = read();
        put(s);
        newline();
        return s;
    }

    public synchronized void displayAt(String s, int line, int c, int attrs, int fg, int bg) {
        moveTo(line, c, attrs);
        put(s);
    }

    public synchronized String acceptAt(int line, int c, int len, int attrs, int fg, int bg, char prompt, String initial) {
        moveTo(line, c, attrs);
        int r = row, c0 = col;
        char fill = (attrs & PROMPT) != 0 ? prompt : ' ';
        String shown = (attrs & UPDATE) != 0 ? initial.stripTrailing() : "";
        put(pad(shown, len, fill));
        row = r;
        col = c0;
        String s = read();
        if (s.isEmpty() && (attrs & UPDATE) != 0) s = initial;
        if (s.length() > len) s = s.substring(0, len);
        put((attrs & SECURE) != 0 ? pad("*".repeat(s.stripTrailing().length()), len, ' ') : pad(s, len, ' '));
        return s;
    }

    private static String pad(String s, int len, char fill) {
        StringBuilder sb = new StringBuilder(s.length() > len ? s.substring(0, len) : s);
        while (sb.length() < len) sb.append(fill);
        return sb.toString();
    }
}
