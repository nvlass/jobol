package jobol.rt;

import java.math.BigDecimal;
import java.sql.Connection;
import java.sql.DatabaseMetaData;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import javax.sql.DataSource;

// EXEC SQL at run time, over JDBC. Each thread has its connection: one set with setConnection (the
// caller commits and closes it), or one jobol opens on first use from the DataSource set with
// setDataSource, or else from the URL in the jobol.sql.url property or JOBOL_SQL_URL (with .user /
// _USER and .password / _PASSWORD). jobol commits and closes its own connection when the run unit
// ends, and rolls it back when the run fails. The driver must be on the classpath.
public final class Sql {
    private Sql() {}

    private static volatile DataSource dataSource;

    // A cursor that UPDATE or DELETE ... WHERE CURRENT OF names is either native, when the driver
    // supports positioned statements (they go to the database as written, for the cursor's name), or
    // keyed: its query also selects the table's key columns, ahead of the program's, and WHERE CURRENT
    // OF becomes WHERE key = the current row's key.
    private static final class Cursor {
        final PreparedStatement ps;
        final ResultSet rs;
        final boolean hold;
        String name;
        boolean nativePositioned;
        String[] keys;
        String noKeys;
        Object[] key;
        boolean onRow;

        Cursor(PreparedStatement ps, ResultSet rs, boolean hold) {
            this.ps = ps;
            this.rs = rs;
            this.hold = hold;
        }

        int hidden() {
            return keys == null ? 0 : keys.length;
        }

        void close() {
            try {
                ps.close();
            } catch (SQLException ignored) {
                // the connection may be gone already
            }
        }
    }

    private static final class State {
        Connection conn;
        boolean own;
        final Map<String, Cursor> cursors = new HashMap<>();
        int names;
        int code;
        String state = "00000";
        String message = "";
        int rows;

        void ok() {
            code = 0;
            state = "00000";
            message = "";
            rows = 0;
        }

        void set(int code, String state, String message) {
            this.code = code;
            this.state = state;
            this.message = message == null ? "" : message;
        }
    }

    private static final ThreadLocal<State> STATE = ThreadLocal.withInitial(State::new);

    public static void setDataSource(DataSource ds) {
        dataSource = ds;
    }

    // A connection the caller manages: jobol neither commits it at the end of a run nor closes it.
    public static void setConnection(Connection c) {
        State s = STATE.get();
        s.conn = c;
        s.own = false;
    }

    private static String setting(String property, String env) {
        String v = System.getProperty(property);
        return v != null ? v : System.getenv(env);
    }

    private static Connection connection(State s) throws SQLException {
        if (s.conn != null && !s.conn.isClosed()) return s.conn;
        Connection c;
        if (dataSource != null) {
            c = dataSource.getConnection();
        } else {
            String url = setting("jobol.sql.url", "JOBOL_SQL_URL");
            if (url == null) {
                throw new SQLException("no database connection: set JOBOL_SQL_URL or -Djobol.sql.url", "08003", -900);
            }
            c = DriverManager.getConnection(url, setting("jobol.sql.user", "JOBOL_SQL_USER"),
                    setting("jobol.sql.password", "JOBOL_SQL_PASSWORD"));
        }
        c.setAutoCommit(false);
        s.conn = c;
        s.own = true;
        return c;
    }

    // A statement with ? for each input host variable; in holds their values (BigDecimal, String or
    // null). out has a letter per INTO variable: n for numeric, x for the rest, upper case when it has
    // an indicator. Returns the row of a SELECT ... INTO (null for a NULL column), or null when there
    // is no row or the statement failed; the outcome is in code(), state() and the rest.
    public static Object[] exec(String sql, Object[] in, String out) {
        State s = STATE.get();
        s.ok();
        try (PreparedStatement ps = connection(s).prepareStatement(sql)) {
            for (int i = 0; i < in.length; i++) ps.setObject(i + 1, in[i]);
            if (out.isEmpty()) {
                if (!ps.execute()) {
                    int n = ps.getUpdateCount();
                    s.rows = Math.max(n, 0);
                    if (n == 0 && changesRows(sql)) s.set(100, "02000", "no row was changed");
                }
                return null;
            }
            try (ResultSet rs = ps.executeQuery()) {
                if (!rs.next()) {
                    s.set(100, "02000", "no row was found");
                    return null;
                }
                Object[] row = row(s, rs, out, 0);
                if (row != null && rs.next()) {
                    s.set(-811, "21000", "SELECT INTO found more than one row");
                    return null;
                }
                return row;
            }
        } catch (SQLException e) {
            fail(s, e);
            return null;
        }
    }

    // The current row, read for host variables described as for exec; null (with the SQLCODE set) when
    // the columns do not fit them.
    private static Object[] row(State s, ResultSet rs, String out, int skip) throws SQLException {
        int columns = rs.getMetaData().getColumnCount() - skip;
        if (columns != out.length()) {
            s.set(-303, "07001", columns + " columns for " + out.length() + " host variables");
            return null;
        }
        Object[] row = new Object[out.length()];
        for (int i = 0; i < row.length; i++) {
            char k = out.charAt(i);
            int col = skip + i + 1;
            row[i] = Character.toLowerCase(k) == 'n' ? rs.getBigDecimal(col) : rs.getString(col);
            if (rs.wasNull()) {
                row[i] = null;
                if (Character.isLowerCase(k)) {
                    s.set(-305, "22002", "column " + (i + 1) + " is NULL and its host variable has no indicator");
                    return null;
                }
            }
        }
        s.rows = 1;
        return row;
    }

    // Cursors, by a key unique to the program and cursor name. OPEN runs the query with the host
    // variables' values at that moment; FETCH moves (0 NEXT, 1 PRIOR, 2 FIRST, 3 LAST, 4 CURRENT,
    // 5 ABSOLUTE n, 6 RELATIVE n) and reads the row; COMMIT closes those not declared WITH HOLD.
    // table is the one WHERE CURRENT OF statements change through this cursor, or null.
    public static void open(String key, String sql, Object[] in, boolean hold, boolean scroll, String table) {
        State s = STATE.get();
        s.ok();
        if (s.cursors.containsKey(key)) {
            s.set(-502, "24502", "cursor " + cursorName(key) + " is already open");
            return;
        }
        PreparedStatement ps = null;
        try {
            Connection conn = connection(s);
            DatabaseMetaData md = conn.getMetaData();
            boolean nativePositioned = table != null && md.supportsPositionedUpdate() && md.supportsPositionedDelete();
            String[] keys = null;
            String noKeys = null;
            String query = sql;
            if (table != null && !nativePositioned) {
                keys = keyColumns(conn, table);
                Matcher m = SELECT.matcher(sql);
                if (keys == null) {
                    noKeys = "table " + table + " has no primary key or unique index for WHERE CURRENT OF";
                } else if (!m.lookingAt()) {
                    noKeys = "WHERE CURRENT OF needs cursor " + cursorName(key) + " to be a plain SELECT";
                    keys = null;
                } else {
                    query = m.group() + String.join(", ", keys) + ", " + sql.substring(m.end());
                }
            }
            ps = conn.prepareStatement(query,
                    scroll ? ResultSet.TYPE_SCROLL_INSENSITIVE : ResultSet.TYPE_FORWARD_ONLY,
                    nativePositioned ? ResultSet.CONCUR_UPDATABLE : ResultSet.CONCUR_READ_ONLY,
                    hold ? ResultSet.HOLD_CURSORS_OVER_COMMIT : ResultSet.CLOSE_CURSORS_AT_COMMIT);
            String name = cursorName(key);
            if (nativePositioned) {
                for (Cursor other : s.cursors.values()) {
                    if (name.equals(other.name)) name = name + "_" + (++s.names);
                }
                ps.setCursorName(name);
            }
            for (int i = 0; i < in.length; i++) ps.setObject(i + 1, in[i]);
            Cursor c = new Cursor(ps, ps.executeQuery(), hold);
            c.name = name;
            c.nativePositioned = nativePositioned;
            c.keys = keys;
            c.noKeys = noKeys;
            s.cursors.put(key, c);
        } catch (SQLException e) {
            if (ps != null) new Cursor(ps, null, false).close();
            fail(s, e);
        }
    }

    public static Object[] fetch(String key, int orientation, int n, String out) {
        State s = STATE.get();
        s.ok();
        Cursor c = s.cursors.get(key);
        if (c == null) {
            s.set(-501, "24501", "cursor " + cursorName(key) + " is not open");
            return null;
        }
        try {
            ResultSet rs = c.rs;
            boolean on;
            switch (orientation) {
                case 1: on = rs.previous(); break;
                case 2: on = rs.first(); break;
                case 3: on = rs.last(); break;
                case 4: on = rs.getRow() > 0; break;
                case 5: on = rs.absolute(n); break;
                case 6: on = rs.relative(n); break;
                default: on = rs.next();
            }
            c.onRow = false;
            if (!on) {
                s.set(100, "02000", "no more rows");
                return null;
            }
            Object[] row = row(s, rs, out, c.hidden());
            if (row != null) {
                c.key = new Object[c.hidden()];
                for (int i = 0; i < c.key.length; i++) c.key[i] = rs.getObject(i + 1);
                c.onRow = true;
            }
            return row;
        } catch (SQLException e) {
            fail(s, e);
            return null;
        }
    }

    // UPDATE ... or DELETE ... without its WHERE CURRENT OF, for the row the cursor is on. After a
    // DELETE the cursor is on no row until the next FETCH.
    public static void positioned(String key, String sql, Object[] in, boolean delete) {
        State s = STATE.get();
        s.ok();
        Cursor c = s.cursors.get(key);
        if (c == null) {
            s.set(-507, "24501", "cursor " + cursorName(key) + " is not open");
            return;
        }
        if (!c.onRow) {
            s.set(-508, "24504", "cursor " + cursorName(key) + " is not on a row");
            return;
        }
        if (!c.nativePositioned && c.keys == null) {
            s.set(-510, "42828", c.noKeys);
            return;
        }
        String where = c.nativePositioned
                ? " WHERE CURRENT OF " + c.name
                : " WHERE " + String.join(" = ? AND ", c.keys) + " = ?";
        try (PreparedStatement ps = connection(s).prepareStatement(sql + where)) {
            for (int i = 0; i < in.length; i++) ps.setObject(i + 1, in[i]);
            if (!c.nativePositioned) {
                for (int i = 0; i < c.key.length; i++) ps.setObject(in.length + i + 1, c.key[i]);
            }
            s.rows = ps.executeUpdate();
            if (s.rows == 0) {
                c.onRow = false;
                s.set(-508, "24504", "the row of cursor " + cursorName(key) + " is no longer there");
            } else if (delete) {
                c.onRow = false;
            }
        } catch (SQLException e) {
            fail(s, e);
        }
    }

    private static final Pattern SELECT = Pattern.compile("\\s*SELECT\\s+(?!(?:DISTINCT|ALL)\\b)", Pattern.CASE_INSENSITIVE);

    // The table's primary key, or else its unique index with the fewest columns, as quoted names; null
    // when it has neither.
    private static String[] keyColumns(Connection conn, String table) throws SQLException {
        DatabaseMetaData md = conn.getMetaData();
        List<String> parts = new ArrayList<>();
        Matcher m = Pattern.compile("\"((?:[^\"]|\"\")+)\"|([^.\"]+)").matcher(table);
        while (m.find()) {
            if (m.group(1) != null) parts.add(m.group(1).replace("\"\"", "\""));
            else if (md.storesLowerCaseIdentifiers()) parts.add(m.group(2).toLowerCase(Locale.ROOT));
            else if (md.storesUpperCaseIdentifiers()) parts.add(m.group(2).toUpperCase(Locale.ROOT));
            else parts.add(m.group(2));
        }
        String name = parts.get(parts.size() - 1);
        String schema = parts.size() > 1 ? parts.get(0) : conn.getSchema();
        List<String> keys = primaryKey(md, schema, name);
        if (keys.isEmpty() && parts.size() == 1) keys = primaryKey(md, null, name);
        if (keys.isEmpty()) return null;
        String q = md.getIdentifierQuoteString().trim();
        String[] quoted = new String[keys.size()];
        for (int i = 0; i < quoted.length; i++) {
            String k = keys.get(i);
            quoted[i] = q.isEmpty() ? k : q + k.replace(q, q + q) + q;
        }
        return quoted;
    }

    private static List<String> primaryKey(DatabaseMetaData md, String schema, String table) throws SQLException {
        TreeMap<Integer, String> pk = new TreeMap<>();
        try (ResultSet rs = md.getPrimaryKeys(null, schema, table)) {
            while (rs.next()) pk.put(rs.getInt("KEY_SEQ"), rs.getString("COLUMN_NAME"));
        }
        if (!pk.isEmpty()) return new ArrayList<>(pk.values());
        Map<String, TreeMap<Integer, String>> indexes = new HashMap<>();
        try (ResultSet rs = md.getIndexInfo(null, schema, table, true, true)) {
            while (rs.next()) {
                String index = rs.getString("INDEX_NAME");
                String column = rs.getString("COLUMN_NAME");
                if (index != null && column != null && !rs.getBoolean("NON_UNIQUE")) {
                    indexes.computeIfAbsent(index, x -> new TreeMap<>()).put(rs.getInt("ORDINAL_POSITION"), column);
                }
            }
        }
        List<String> best = new ArrayList<>();
        for (TreeMap<Integer, String> cols : indexes.values()) {
            if (best.isEmpty() || cols.size() < best.size()) best = new ArrayList<>(cols.values());
        }
        return best;
    }

    public static void close(String key) {
        State s = STATE.get();
        s.ok();
        Cursor c = s.cursors.remove(key);
        if (c == null) s.set(-501, "24501", "cursor " + cursorName(key) + " is not open");
        else c.close();
    }

    private static String cursorName(String key) {
        return key.substring(key.indexOf('/') + 1);
    }

    private static void closeCursors(State s, boolean all) {
        for (Iterator<Cursor> it = s.cursors.values().iterator(); it.hasNext(); ) {
            Cursor c = it.next();
            if (all || !c.hold) {
                c.close();
                it.remove();
            }
        }
    }

    private static boolean changesRows(String sql) {
        String t = sql.stripLeading().toUpperCase(Locale.ROOT);
        return t.startsWith("UPDATE") || t.startsWith("DELETE") || t.startsWith("INSERT") || t.startsWith("MERGE");
    }

    public static void commit() {
        end(true, false);
    }

    public static void rollback() {
        end(false, false);
    }

    // The end of a run unit: jobol's own connection is committed (or rolled back) and closed.
    public static void endRun() {
        State s = STATE.get();
        if (s.own) end(true, true);
        else closeCursors(s, true);
    }

    public static void abortRun() {
        State s = STATE.get();
        if (s.own) end(false, true);
        else closeCursors(s, true);
    }

    private static void end(boolean commit, boolean close) {
        State s = STATE.get();
        s.ok();
        closeCursors(s, close || !commit);
        if (s.conn == null) return;
        try {
            if (!s.conn.isClosed()) {
                if (commit) s.conn.commit();
                else s.conn.rollback();
            }
        } catch (SQLException e) {
            fail(s, e);
        } finally {
            if (close) {
                try {
                    s.conn.close();
                } catch (SQLException ignored) {
                    // closing after a failed commit
                }
                s.conn = null;
                s.own = false;
            }
        }
    }

    private static void fail(State s, SQLException e) {
        String state = e.getSQLState() == null ? "58000" : e.getSQLState();
        String message = e.getMessage() == null ? state : e.getMessage();
        s.set(sqlcode(e, state), state, message.length() > 70 ? message.substring(0, 70) : message);
    }

    // DB2's drivers report the SQLCODE as the error code; for others it comes from the SQLSTATE, for the
    // conditions programs usually test. Anything else is -1, with the driver's SQLSTATE.
    static int sqlcode(SQLException e, String state) {
        if (e.getErrorCode() < 0) return e.getErrorCode();
        switch (state) {
            case "23505": return -803;
            case "23503": return -530;
            case "23502": return -407;
            case "22001": return -404;
            case "22003": return -406;
            case "21000": return -811;
            case "24000": case "24504": return -508;
            case "40001": return -911;
            case "42S02": case "42P01": return -204;
            case "42S22": case "42703": return -206;
            default:
                if (state.startsWith("08")) return -900;
                if (state.startsWith("42")) return -104;
                return -1;
        }
    }

    public static int code() { return STATE.get().code; }
    public static String state() { return STATE.get().state; }
    public static String message() { return STATE.get().message; }
    public static int messageLength() { return STATE.get().message.length(); }
    public static int rows() { return STATE.get().rows; }
    public static String warning() { return STATE.get().code > 0 && STATE.get().code != 100 ? "W" : " "; }
    public static boolean isError() { return STATE.get().code < 0; }
    public static boolean isNotFound() { return STATE.get().code == 100; }
    public static boolean isWarning() { int c = STATE.get().code; return c > 0 && c != 100; }

    // VARCHAR host variables: the text's first len characters, and the length of what was stored.
    public static String varchar(String text, BigDecimal len) {
        return text.substring(0, Math.max(0, Math.min(text.length(), len.intValue())));
    }

    public static BigDecimal varLength(String value, int max) {
        return BigDecimal.valueOf(Math.min(value.length(), max));
    }
}
