package org.kissweb.restServer;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Tests the in-memory compile and load used for Java services.
 */
class JavaServiceTest {

    private static final String CODE =
            "package services;\n" +
            "import java.util.function.Supplier;\n" +
            "public class Svc {\n" +
            "    private static class Nested { String get() { return \"nested\"; } }\n" +
            "    enum Color { RED }\n" +
            "    public String run() {\n" +
            "        String localMarker = \"VERSION\";\n" +
            "        Supplier<String> s = new Supplier<String>() { public String get() { return \"anon\"; } };\n" +
            "        return new Nested().get() + s.get() + Color.RED + localMarker;\n" +
            "    }\n" +
            "}\n";

    private static Object run(Class<?> c) throws Exception {
        return c.getMethod("run").invoke(c.getDeclaredConstructor().newInstance());
    }

    @Test
    void nestedAndAnonymousClassesLoad() throws Exception {
        assertEquals("nestedanonREDVERSION", run(JavaService.compileAndLoad("services.Svc", CODE)));
    }

    @Test
    void eachLoadIsIndependent() throws Exception {
        Class<?> a = JavaService.compileAndLoad("services.Svc", CODE.replace("VERSION", "A"));
        Class<?> b = JavaService.compileAndLoad("services.Svc", CODE.replace("VERSION", "B"));
        assertEquals(a.getName(), b.getName());
        assertNotSame(a, b);
        assertEquals("nestedanonREDA", run(a));
        assertEquals("nestedanonREDB", run(b));
    }

    @Test
    void codeThatDoesNotCompileGivesNull() throws Exception {
        assertNull(JavaService.compileAndLoad("services.Bad", "package services; public class Bad { int x = ; }"));
    }
}
