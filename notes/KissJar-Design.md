# Kiss.jar: design

Status: phases 1 to 3 (section 8) and their documentation (6) are done; the pilot (4) is converted and being tried; the other applications (5) are not converted. Written 2026-12-29.

## 1. Goal

An application holds one Kiss file, `libs/Kiss.jar`, instead of a copy of the
Kiss source. Upgrading replaces that file. Everything the application needs from
Kiss, front end included, comes out of it.

Not a goal: changing how an application is written. Services, screens,
`KissInit.groovy`, `application.ini`, hot reload and the deployed WAR work as now.

## 2. What was checked

Tested in a scratch copy of the built system, on Tomcat, with every
`org.kissweb` class moved out of `WEB-INF/classes` into `WEB-INF/lib/Kiss.jar`:

| Item | Result from the jar |
|---|---|
| Startup listener, `/rest`, `log4j2.xml`, security headers filter | works |
| Login, SQLite pool | works |
| Groovy service; Java service (compiled at run time against the jar) | works |
| Lisp service | **fails**: `ABCL.init()` reads `../classes/org/kissweb/lisp/` from disk. Works once the files are there. Fix in 5.4 |

Not tested: Windows, Electron, the OAuth servlets when configured, IDE runs.

Each application's framework files were compared with every version in Kiss's git
history. Any file not in that history is a local change:

| Application | Changes to framework files | Notes |
|---|---|---|
| TenantManagement | none | inline script current |
| SvnHub | none | 9 own files in `frontend/lib`; 3 own tests in `src/test/core/com/svnhub`; older inline script |
| Ownsona | `AI/KnowledgeBase.md` | no `frontend/kiss` |
| LLMChat | `kiss/Utils.js`, one block (report URL) | older inline script, which does not match the hash in its own filter; no `SystemInfo.js` or `routes.js` |

So converting is mostly an upgrade from an old Kiss, not a merge.
Stack360 itself, LLM-ERP and Code-RAG were not examined.

`upgrade-kiss` used to run `rsync --delete` on all of `src/test/core`, which would have
deleted SvnHub's three tests. It is now limited to `org/kissweb`.

## 3. Layout

### Kiss.jar

```
org/kissweb/**                      classes, including the build classes
org/kissweb/lisp/*.lisp
log4j2.xml
META-INF/MANIFEST.MF                Kiss-Version, Kiss-Commit
META-INF/kiss/frontend/kiss/**      front-end framework
META-INF/kiss/frontend/lib/**       ag-grid, ckeditor
META-INF/kiss/web-secure.xml, web-unsafe.xml
META-INF/kiss/index.html            reference copy, for the check in 5.5
META-INF/kiss/KnowledgeBase.md
```

About 1.5 MB. The front end is deliberately not in `META-INF/resources`: Tomcat
would then serve a second copy at the same URLs.

Tests, `Tasks`, `Test.java` and the sources are left out. Sources go in a separate
`Kiss-sources.jar` for the debugger. They must not share the jar: `javac` may
compile a `.java` it finds on the class path.

### Application

```
bld, bld.cmd, SimpleWebServer.jar   copied by upgrade-kiss
libs/Kiss.jar                       committed
libs/abcl.jar, commons-*.jar        committed, as now
src/main/precompiled/Tasks.java     short; see 4
src/main/backend/, src/main/frontend/, src/test/core/    the application's own
src/main/WEB-INF/                   optional overrides; see 5.3

src/main/frontend/kiss/             unpacked, ignored
src/main/frontend/lib/<Kiss files>  unpacked, ignored by name
AI/KnowledgeBase.md                 unpacked, ignored
src/main/.kiss-manifest             ignored
```

`src/main/core` no longer exists in an application.

### Why the jar is committed and has no version in its name

`bld` cannot compile `Tasks.java` without Kiss.jar, so `Tasks.java` cannot be what
says which jar to download. Committing it, as is done for `abcl.jar`, avoids that,
works offline, and ties each application revision to an exact Kiss. A fixed name
means an upgrade overwrites the file, so two versions can never both be on the
class path. `bld version` prints the version from the manifest.

This replaces the earlier suggestion of a `kissVer` setting and a GitHub download.

## 4. Build classes

`BuildUtils` and `KissBuildUtils` stay as they are, plus one new class,
`org.kissweb.KissTasks`, holding the standard tasks now in `Tasks.java`.

Tasks become **instance** methods. With static methods, an overriding `war()` in
the application would not be the one the framework's `build()` calls.
`BuildUtils.build` gains an overload taking a tasks object; the existing `Class`
form stays, so static task classes keep working. The overload must ignore methods
declared by `Object` (`bld wait`, `bld notify`).

A complete application `Tasks.java`:

```java
import org.kissweb.KissTasks;
import static org.kissweb.BuildUtils.*;

public class Tasks extends KissTasks {

    public static void main(String[] args) throws Exception {
        new Tasks().run(args, 8300);                 // port base
    }

    @Override
    protected void databaseDrivers(ForeignDependencies dep) {
        postgresql(dep);
        sqlite(dep);
    }

    @Override
    protected void applicationDependencies(ForeignDependencies dep) {
        dep.add(LIBS, "https://repo1.maven.org/maven2/org/jline/jline/3.26.3/jline-3.26.3.jar");
    }
}
```

| Overridable | Default |
|---|---|
| `coreDependencies` | what Kiss needs, at the versions that Kiss was built with |
| `databaseDrivers` | all drivers Kiss downloads now |
| `testDependencies` | JUnit |
| `applicationDependencies`, `applicationLocalDependencies` | none |
| `warName` | `Kiss.war` |
| `distName` | `warName` without `.war` |
| `afterStage(dir)` | nothing; runs after `work/exploded` is filled |
| any task | the standard one; call `super.war()` to extend |

Library versions therefore travel with Kiss.jar. `downloadAll` already removes
superseded ones. An application's new public methods are tasks, as now.

**Kiss itself uses the same class.** If `src/main/core/org/kissweb/KissTasks.java`
exists, the build compiles Kiss from source; otherwise it uses the jar. There is no
setting. Kiss-only tasks (`jar`, `KissGP`, the framework tests) stay in Kiss's own
`Tasks.java`.

## 5. Build steps

### 5.1 `bld` start-up

One script for Kiss and applications:

1. Rebuild the builder if `Tasks.java`, `libs/Kiss.jar`, or (Kiss only) a build
   source is newer than `work/builder/Tasks.class`.
2. Compile into `work/builder`, and run, with `work/builder`, `libs/commons-*.jar` and, in
   an application, `libs/Kiss.jar` on the class path. Not `libs/*`: Windows cannot delete a
   jar the running builder has open, and `realclean` and pruning delete jars.

`work/builder` is new. The builder now runs out of `work/exploded`, which 5.2 has
to delete. The commons versions are no longer written into `bld` and `bld.cmd`.

### 5.2 When Kiss.jar changes

`KissJar.unpack()` runs before every build task, and `KissJar.removeStale()` before staging. It compares the jar's SHA-256
with the saved one. Hashes, not dates: putting back an older jar must also count.

If `src/main/.kiss-manifest` does not match:

1. **Check for edits.** Stop, listing the files, if any unpacked file no longer
   matches its hash in the manifest. If `frontend/kiss` exists with no manifest
   (an unconverted application), stop if it differs from the jar.
2. Delete the files the manifest lists, then unpack the jar's. Files not listed,
   such as SvnHub's in `lib`, are never touched.
3. Write the new manifest: jar hash, then path and hash of each file.

If `work/kiss.sha` does not match or is missing:

4. Delete `work/exploded`. Old `org/kissweb` classes there would hide the jar's,
   and the application's classes must be recompiled against the new Kiss.
5. Delete `WEB-INF/lib`, `WEB-INF/classes`, `kiss` and `lib` under
   `tomcat/webapps/ROOT`. Not all of `ROOT`: it can hold the live `oauth.db`.

If `src/main/frontend/index.html` does not refer to `kiss/` (Ownsona), or a `usesFrontend()`
override returns false, the front-end files are not unpacked.

`frontendDirectories()` names the directories that hold a Kiss front end. The default is
`src/main/frontend` itself. YumYum2 has its Kiss front end in `admin`, beside two React ones,
all in one WAR. Each directory gets its own copy, since pages load `kiss/` and `lib/` relative
to their own address.

### 5.3 Staging `work/exploded`

As `buildSystem()` now, except that Kiss.jar arrives with the rest of `libs`, only
`precompiled` and the tests are compiled, and `web.xml` comes from the jar.

`src/main/WEB-INF/web-secure.xml`, `web-unsafe.xml` or `log4j2.xml`, if present,
is used instead of Kiss's. A split deployment needs this for its CORS origins.

### 5.4 Changes to the framework

- **`ABCL`**: load the four Lisp files through the class loader, not by path. This
  also covers running with source, where it looks in `src/main/core`, which an
  application will no longer have. Done.
- **Bytecode level**: compile the jar with `--release 17`. Built plainly on Java 21
  it would not run on the Java 17 that Kiss supports. Done.
- **`pom` task**: describe `libs/Kiss.jar` in the application's `pom.xml`.

### 5.5 The inline script in `index.html`

This is the one framework piece that must stay in an application file. Its hash is
fixed in `SecurityHeadersFilter`; if they differ, the browser blocks the script and
the page is blank when served by Tomcat, though not from the dev server.

`KissJar.checkIndex()` compares the application's script with the jar's reference copy. On a
difference, `develop` warns and `war` fails, naming both files. It does not edit
`index.html`. Applications with no inline script, or with `SecurityHeaders = false`,
are skipped.

## 6. Everyday use

**Upgrade an application**, from the Kiss clone:

```
./upgrade-kiss ~/GitHub.blakemcbride/SvnHub
```

It builds the jar, then copies `Kiss.jar`, `bld`, `bld.cmd`,
`SimpleWebServer.jar` and the committed library jars. It deletes nothing, and
refuses an application that still has `src/main/core`. The next `./bld` does the rest.

**Fix Kiss while working on an application.** Make the fix in the Kiss clone and run
`upgrade-kiss`. For a front-end fix, editing the unpacked file and reloading is fine
for trying it; the check in 5.2 makes sure it is copied back to Kiss, not lost.

**New application.** `new-app` also removes `src/main/core`, the framework tests and
the unpacked files, installs the jar, the short `Tasks.java` and the ignore entries.

## 7. Converting an application

1. Commit everything first.
2. Deal with local changes (section 2). LLMChat and Ownsona have some.
3. Delete `src/main/core`, `src/main/frontend/kiss`, Kiss's files in
   `src/main/frontend/lib`, and Kiss's tests (`src/test/core/org/kissweb`).
4. Remove those paths and `AI/KnowledgeBase.md` from version control and ignore
   them (`.gitignore`; `svn:ignore` for TenantManagement).
5. Replace `Tasks.java` with the short form: port, drivers, own libraries, own tasks.
6. Run `upgrade-kiss`, bring the script in `index.html` up to date, run `./bld develop`.
7. Test login, a grid, a popup, a report, and the WAR through Tomcat.

`convert-to-jar` does steps 3 to 6, except for the application's own tasks. It also
removes unmodified files of Kiss that an application does not need. To undo, revert the commit and run `./bld clean`.

## 8. Order of work

| Phase | Work | Done when |
|---|---|---|
| 1 | `ABCL` fix; `--release 17`; complete `Kiss.jar` and sources jar | Kiss's tests pass; Lisp service runs from the jar |
| 2 | `KissTasks`; tasks object in `BuildUtils`; `work/builder`; new `bld`, `bld.cmd` | Kiss builds, runs and makes a WAR as before |
| 3 | `KissJar`, script check, new `upgrade-kiss` and `new-app` | a new application builds from the jar; upgrade, downgrade and edited-file cases tested |
| 4 | Pilot: TenantManagement | its normal test and a test deployment pass |
| 5 | SvnHub, Ownsona, then LLMChat | each passes its own tests |
| 6 | Book chapter 4, manual `setup.tex`, `KnowledgeBase.md` | |

Phases 1 and 2 change nothing for existing applications, which can stay
unconverted as long as needed. But once `upgrade-kiss` changes in phase 3, an
application must be converted before it can take a newer Kiss.

## 9. Costs

- No patching Kiss inside an application.
- Each upgrade adds about 1.5 MB to the application's repository.
- Searching an application no longer finds Kiss's Java source; use the Kiss clone or
  the sources jar. The front-end source is still on disk.
- After a fresh checkout, `frontend/kiss` is missing until `./bld` is run once.

## 10. Decisions

All three agreed by Blake on 2026-12-29.

1. Commit Kiss.jar in each application (section 3).
2. Unpack `AI/KnowledgeBase.md` from the jar. `upgrade-kiss` does not copy it now, so the
   copies drift.
3. Pilot on TenantManagement. It has no local changes and its
   front end is closest to current.
