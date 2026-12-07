package jobol.rt;

import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

// Holds one set of loaded programs. A program's storage is static, so two loaders holding the
// same program give two independent copies of it. CALL looks in the caller's own loader first, so
// each copy also gets its own subprograms.
public final class ProgramLoader extends ClassLoader {
    private final Map<String, Class<?>> programs = new ConcurrentHashMap<>();

    public ProgramLoader(ClassLoader parent) {
        super(parent);
    }

    public ProgramLoader() {
        this(ProgramLoader.class.getClassLoader());
    }

    // Defines a program class; defining a name this loader already holds returns the existing class.
    public synchronized Class<?> define(String name, byte[] bytes) {
        Class<?> c = programs.get(name);
        if (c == null) {
            c = defineClass(name, bytes, 0, bytes.length);
            programs.put(name, c);
        }
        return c;
    }

    public Class<?> program(String name) {
        return programs.get(name);
    }

    @Override
    protected Class<?> findClass(String name) throws ClassNotFoundException {
        Class<?> c = programs.get(name);
        if (c == null) throw new ClassNotFoundException(name);
        return c;
    }
}
