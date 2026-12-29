import org.kissweb.KissTasks;

/**
 * The build tasks of this application, which is a front end that uses the back end of another application.
 * The usual ones are inherited from KissTasks.
 * <br><br>
 * To add a task, add a public method with no parameters.  A task named abcDef is run with "bld abc-def".
 * To change a task, override it.
 */
public class Tasks extends KissTasks {

    /**
     * The development port of this front end.  It must not be one that the back end,
     * or another front end, uses.
     */
    private static final int portBase = 8100;

    /**
     * Main entry point for the build system.
     *
     * @param args the arguments to the program
     * @throws Exception if the build system fails
     */
    public static void main(String[] args) throws Exception {
        new Tasks().run(args, portBase);
    }

    /**
     * The file name of the war file.  Front ends on one server need different ones.
     */
    @Override
    protected String warName() {
        return "Frontend.war";
    }
}
