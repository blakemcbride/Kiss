# KISS Web Development Framework Knowledge Base

## Important Instructions
**This file must be updated whenever new information about the Kiss framework is discovered or learned. Any significant findings, patterns, configurations, or solutions should be documented here immediately.**

**CRITICAL: Kiss is a generic, application-neutral framework. All changes to Kiss core code, configuration options, documentation, and comments must remain completely free of references to any specific application, third-party product, or proprietary technology. Never reference specific application names, specific non-SQL databases, or any application-specific concepts in framework code or documentation. Use generic terms such as "alternative data store" rather than naming specific products.**

### Keeping Generic Code Generic (operational checklist)

The CRITICAL rule above is easy to state and easy to violate in practice. Apply these operational rules whenever a change would touch generic framework code.

**Generic (framework) — application-neutral; treat as read-only, change only when unavoidable and only generically:**
- `src/main/frontend/kiss/**` — frontend framework and components
- `src/main/core/**` — core Java framework
- `src/main/precompiled/**` — shared utilities (an application may add its own utility classes here, but must not alter framework-owned ones)
- `AI/KnowledgeBase.md` — this document: the generic Kiss-framework reference (see "Documentation and where knowledge lives" below)

**Application-specific — the normal work area; all app code, values, and branding go here:**
- `src/main/backend/**` — services and business logic
- `src/main/frontend/**` except `kiss/` — application screens, application theme CSS, application JavaScript
- `src/main/backend/application.ini` — all secrets, URLs, keys, and per-deployment config
- `AI/ApplicationDetails.md` — this application's own notes (per application; never shared)

**Documentation and where knowledge lives.** This file, `AI/KnowledgeBase.md`, is the generic Kiss-framework reference. It is itself a shared framework artifact: it must read **identically for every Kiss application** (kept in sync with the canonical framework repository) and must contain **only** generic, application-neutral material. Application-specific notes — anything that names or is tuned to one application — belong in that application's `AI/ApplicationDetails.md`, which is never shared. When generic framework knowledge or code first appears inside an application, **upstream it**: move the code into the framework tree and the documentation into this file, so every application benefits and the shared artifacts stay in sync; keep only the application-specific remainder in the app.

**Rules for any change that does touch a generic file:**
1. No application-specific references — no application, product, or company names, and no application-domain concepts, in code, comments, documentation, or identifiers. Use neutral generic terms.
2. No brand-specific values baked in — colors, logos, copy, fonts, URLs, or dimensions tuned to one application. (For example, never hardcode a brand color such as `rgba(r, g, b)` inside a framework component.)
3. No secrets or environment literals — URLs, API keys, passwords, and tokens belong in `application.ini`, read via `MainServlet.getEnvironment()`.
4. Parameterize instead of hardcoding — expose application-specific values as CSS custom properties, configuration keys, or override hooks WITH NEUTRAL DEFAULTS in the framework; the application supplies its specifics from the application layer (application theme CSS, `application.ini`). Example: the framework reads a `--kiss-glow-color` CSS variable with a neutral default, and the application sets its own brand color in its theme file.
5. The change must be a generic capability any Kiss application could use — never something that only makes sense for one application.
6. When a component's behavior or API changes, update its documentation in `src/main/frontend/kiss/component/components.js` in the same change.

**Before committing, self-check the diff of every generic file:**
- Grep it for the application's name and for any brand color/value — there must be ZERO matches in generic files.
- Confirm the change would make sense in a brand-new, unrelated Kiss application.
- In the commit message / PR description, explicitly list every generic framework file you changed and why, so it can be reviewed and synchronized across the framework and its applications.

If a change seems to require application-specific behavior inside a generic file: stop, move it to the application layer instead, or ask.

## Overview
KISS is a **Kiss Framework application** - a full-stack Java web framework designed for rapid business application development. It includes both front-end and back-end already integrated and running as a basic example application. The framework emphasizes simplicity, productivity, and the ability to make changes while the system is running without requiring compilation or restarts.

## Architecture

### Technology Stack
- **Backend:** Java 17+, Groovy, ABCL (Lisp support)
- **Frontend:** JavaScript/HTML/CSS with custom UI components (custom HTML tags)
- **Database:** PostgreSQL, MySQL, MS SQL Server, Oracle, SQLite
- **Build System:** Custom "bld" system (Maven/Gradle not used)
- **Server:** Tomcat 11.x (Jakarta EE 11, Servlet 6.1) - embedded

### Directory Structure
```
Kiss/
├── src/
│   ├── main/
│   │   ├── core/          # Core Java framework code (DO NOT MODIFY)
│   │   ├── backend/       # Backend application code (Groovy/Java/Lisp services)
│   │   ├── frontend/      # Frontend web application
│   │   │   └── kiss/      # Framework components (DO NOT MODIFY)
│   │   └── precompiled/   # Shared Java utilities accessible throughout application
│   └── test/              # Unit tests
├── libs/                  # Third-party JAR dependencies
├── manual/                # Documentation (main manual)
│   └── jsdoc/            # Frontend API documentation
├── work/                  # Build output directory
│   └── javadoc/          # Backend JavaDoc documentation
├── tomcat/                # Embedded Tomcat server
│   └── logs/             # Server logs (catalina.out)
└── target/                # Maven/IDE output
```

## Key Components

### Backend Structure
- **MainServlet.java**: Main JSON-RPC server entry point at `/rest` with async request handling
- **Service Layer**: Multi-language support (Java/Groovy/Lisp)
- **Database Layer**: Custom ORM-like abstraction (Connection, Command, Cursor, Record)
- **Queue Manager**: Asynchronous request handling with configurable worker threads
- **Authentication**: Built-in user authentication and session management
- **Cron Support**: Built-in task scheduler for periodic tasks

### Frontend Structure
- **Component System**: Custom UI components (TextInput, DateInput, DropDown, CheckBox, etc.)
- **Utility Libraries**:
  - DateUtils - Date manipulation (dates as YYYYMMDD integers)
  - TimeUtils - Time manipulation (times as HHMM integers)
  - DateTime - Combined date/time operations (wrapper around ZonedDateTime)
  - NumberUtils - Number formatting and validation
  - Server - AJAX communication with backend
  - Utils - General utilities and UI helpers
- **Grid Support**: AG-Grid integration for data tables
- **Editor**: CKEditor integration for rich text
- **Mobile**: Separate mobile-responsive pages

## Notable Features

1. **Hot Reload Development** — backend services under `src/main/backend/` compile and load without a restart (see "Hot Reload" for the exact scope)

2. **Multi-Language Services** — write services in Java, Groovy, or Lisp

3. **Database Operations**
   - Simplified CRUD with Record/Connection pattern
   - Support for multiple database vendors
   - Connection pooling via C3P0

4. **Report Generation**
   - PDF reports via Groff integration
   - CSV export capabilities
   - Temporary file management

5. **File Upload Handling**
   - Native multipart/form-data support
   - Automatic file management

6. **LLM Integration**
   - Ollama integration ready (`org.kissweb.llm.Ollama`) — single-prompt `send()` (`/api/generate`) plus multi-turn, role-structured `chat(messages)` / `chat(messages, tools)` (`/api/chat`), which gives correct per-model chat templating, explicit system/user/assistant roles, and a `tools` hook for function calling. The blocking calls request `stream:false` (a single JSON object). Streaming overloads `send(prompt, Consumer<String> onToken)` and `chat(messages, onToken)` request `stream:true`, deliver each chunk to `onToken` as the model produces it, and also return the full assembled text (pass `null` for `onToken` to just assemble); they read Ollama's newline-delimited stream via `RestClient.streamCall`
   - OpenAI API support (`org.kissweb.llm.OpenAI`) — chat completions, streaming, images, and embeddings. The provider serves models through two endpoints (chat completions and the newer responses endpoint), and some models are available only on the latter. By default (`Api.AUTO`) this is handled automatically. Routing rule: a model whose id ends in `-pro` (e.g. `o1-pro`, `gpt-5-pro`) or that was previously learned is responses-only and goes straight to the responses endpoint (`OpenAI.isResponsesOnlyModel`); any other model goes to chat completions, and a failure that `OpenAI.isResponsesRequiredError(status, body)` accepts re-sends the same request to responses — nothing has been delivered to the caller yet, so the retry is invisible. Eligible failure: HTTP 404 whose body contains `/responses`, or whose error message says "not a chat model", or whose error `param` is `model` (but not code `model_not_found`, a plain unknown model). The retry happens at most once per call; if the responses call also fails, its exception propagates (no loop). The model is added to the JVM-wide responses-only set only after the responses call succeeds, so later requests go straight to it and an unknown model is never remembered. For `-pro` models the responses body omits `temperature`/`top_p` (they reject sampling parameters) and sends `reasoning.effort` only when the caller flagged a reasoning model; neither endpoint sends a max-token limit `setApi(Api.CHAT_COMPLETIONS)` / `setApi(Api.RESPONSES)` pin one endpoint (e.g. for a gateway implementing only one); `setResponsesUrl(String)` overrides the responses URL globally, as `setUrl(String)` does for chat completions. Because `send()` is built on `stream()`, both paths get this routing
   - Anthropic (Claude) API support (`org.kissweb.llm.Anthropic`) — `temperature` and `top_p` are sent to the Messages API only when the caller explicitly sets them via `setTemperature`/`setSampling`; the two setters are mutually exclusive (setting one clears the other), and by default neither is sent. This matters because the current Anthropic Messages API rejects a request that specifies both `temperature` and `top_p` together for current models (HTTP 400 `invalid_request_error`); sending neither lets the model apply its own default and is the configuration verified to work out of the box
   - OpenRouter support (`org.kissweb.llm.OpenRouter`) — OpenAI-compatible cloud gateway to many model providers (models named `provider/model`, e.g. `openai/gpt-4o`) through one API key; same `send`/`stream` API as the other cloud classes, plus optional model fallback routing (`setFallbackModels`; OpenRouter rejects invalid model IDs outright — fallback engages only between valid models when a provider fails), unified reasoning-effort control (`setReasoningEffort`), and attribution headers (`setSiteUrl`/`setSiteName`)
   - **Conversation with tool calling** — the four provider classes implement `ToolChat`: `Reply chat(Conversation, List<Tool>)` / `chat(conversation, tools, Duration timeout)`, not streamed. One call, one reply; Kiss runs no tool and does not loop. `Conversation` (system prompt, `addUser`, `addAssistant`, `add(Reply)`, `addToolResult`, `addToolError`, `size`/`truncate`) is provider neutral; `Tool(name, description, inputSchema)` or `Tool.fromMCP(descriptor)`; `Reply` has `getText`, `getToolCalls`, `getStopReason` (`FINISHED`, `WANTS_TOOLS`, `LENGTH`, `REFUSED`), `getInputTokens`/`getOutputTokens` (`Integer`, null if unreported). Tool calls are reported only with `WANTS_TOOLS`. `ToolCall.getArgumentsError()` is non-null when the model sent unreadable arguments. A turn recorded from a `Reply` is sent back to the same wire format unchanged (Anthropic content blocks with thinking and signatures, OpenAI responses output items, OpenRouter `reasoning_details`, Ollama message). Every requested call needs a result before the next `chat`; keep the system prompt and tool list the same for the whole conversation. Interrupting the calling thread aborts the HTTP request (`InterruptedException`); a timeout throws `HttpTimeoutException` (default 10 minutes; `Ollama`: `setTimeoutSeconds`); a model without tools throws `ToolsNotSupportedException` when the provider says so (Ollama, OpenRouter). No retries. `OpenAI` selects the endpoint as `send` does, and in `AUTO` also moves a request with tools to responses on an HTTP 400 naming `/v1/responses` (remembered for tool requests only). `Ollama.setContextLength(tokens)` sets `num_ctx` for `ToolChat` calls; without it the server's default applies, and Ollama silently drops the oldest part of a longer request. Tests: `src/test/core/org/kissweb/llm/ToolChatTest.java`
   - **Per-instance endpoint URL** — `Anthropic(apiKey, model, url)`, `OpenAI(apiKey, model, reasoningModel, url)` and `OpenRouter(apiKey, model, url)` take the request URL as the last argument (`Anthropic`: Messages URL; `OpenAI` and `OpenRouter`: chat completions URL). The value is held in a `private final` instance field and resolved at request time: a non-blank URL is used as given, `null`/blank (after trim) falls back to the class-wide static set by `setUrl(String)`. The static `setUrl` is JVM-global (every instance without its own URL sees it), so a multi-tenant application must use the constructor overload, never `setUrl`, to give each tenant its own endpoint — otherwise one tenant's URL receives another tenant's key and prompts. `OpenAI`'s responses and models URLs, and the models URLs of the other classes, remain static-only. `Ollama` already takes its URL per instance.
   - **Opt-in web search** — `OpenAI`, `Anthropic` and `OpenRouter` each have an instance method `setWebSearch(boolean)` (default off; when off the request is byte-identical to one without the feature; `Ollama` has none, being local). The provider runs the searches server-side and the caller still gets one text stream from `send`/`stream`. Wire shapes: `Anthropic` adds `"tools": [{"type":"web_search_20250305","name":"web_search"}]` (basic version, no beta header; later versions add dynamic filtering and need `allowed_callers` handling); the streaming parser already forwards every `text_delta` from every text block and ignores `server_tool_use`/`web_search_tool_result`/`citations_delta`, so the answer around the searches is concatenated with no parsing change. `OpenAI` treats web search as a responses-endpoint tool: when enabled it always routes to the responses endpoint (overriding AUTO routing and a pinned `Api.CHAT_COMPLETIONS`) and adds `"tools": [{"type":"web_search"}]`; search progress events (`response.web_search_call.*`, `web_search_call` items) fall into the parser's ignore-default. `OpenRouter` adds `"plugins": [{"id":"web"}]` (model id untouched, preferred over the `:online` suffix). A provider rejection of the search request surfaces through the normal HTTP-error exception; there is deliberately no retry without the tool
   - All three cloud classes (`OpenAI`, `Anthropic`, `OpenRouter`) throw an exception on failed calls carrying the HTTP status and the provider's error body — including errors reported mid-stream as SSE error events — rather than returning silently empty text; the status and error body are also kept in `getResponseCode()`/`getResponseString()`
   - **Model listing** — every LLM class exposes `List<String> getAvailableModels()`, returning the vendor's model ids unfiltered and in the order the vendor reports them (no sorting; filtering, if wanted, is an application concern, not Kiss's). `Ollama.getAvailableModels()` (`GET /api/tags`) declares `throws IOException`; the three cloud classes declare `throws Exception` to match their own `send()`/`stream()` convention (non-2xx or a malformed response throws with the HTTP status and error body, same as a failed `send`/`stream` call). Each cloud class calls its own models endpoint — `Anthropic` (`GET /v1/models?limit=1000`, `x-api-key` + `anthropic-version` headers, ids at `data[].id`), `OpenAI` (`GET /v1/models`, `Authorization: Bearer`, ids at `data[].id`), `OpenRouter` (`GET /v1/models`, works unauthenticated — the `Authorization` header is only added when an API key is present — ids at `data[].id`) — each with its own static `setModelsUrl(String)` override (global, mirroring the class's existing `setUrl`/`setVersion`/`setResponsesUrl` pattern) for proxies/gateways/testing. The call needs no model name, so it works on an instance constructed with a `null`/placeholder model (no constructor dereferences the model argument)

7. **Desktop Support**
   - Electron compatibility for desktop apps

## Configuration

### Application Configuration (application.ini)
```ini
DatabaseType =  <database type>
DatabaseName = <database name>
MaxWorkerThreads = 30
UserInactiveSeconds = 900
```

`application.ini` supports named `[section]`s. `MainServlet.readIniFile("application.ini", "main")` (called from `KissInit.groovy`) flattens only the `[main]` section into the global environment read by `MainServlet.getEnvironment(key)`. Other sections are not in that flat map; read them directly with `IniFile.load("application.ini")` and `get(section, key)` / `getSectionNames()` (this is how the OAuth client reads its `[OAuthClient *]` sections).

### Ini File Path Resolution (org.kissweb.IniFile)

`IniFile.load(String)` and `IniFile.save(String)` resolve a filename the **same** way (a single shared rule): an absolute path is used verbatim; a relative path is resolved against `MainServlet.getApplicationPath()` (the backend directory), or against the current working directory when the application path is not set (null/empty). A file written with a given relative name is therefore read back with that same name. (Constructing `new IniFile(fname)` followed by no-arg `save()` writes to whatever path was supplied/loaded.)

### Database Connection Failure at Startup

When a database **is** configured in `application.ini` but cannot be reached at
startup (server down, database dropped/nonexistent, bad credentials), Kiss
logs an unmistakable multi-line FATAL banner naming the database and the
underlying error, and then fails this web application's deployment. The
servlet container (Tomcat) itself is deliberately left running — a bad
database must never take down the container or other applications it hosts on
a production system. Note that with the context disabled, requests get a bare
404/503 with no application headers, which browsers may misreport (e.g. as a
CORS policy failure) — the banner in `tomcat/logs/catalina.out` is where the
real cause is found. Running with **no** database configured remains supported
and is unaffected.

Implementation: `MainServlet.databaseConnectionFatal()` (logs the banner),
invoked from the `makeDatabaseConnection()` failure path in
`initializeSystem()`, which then throws to abort the context.

### Secrets and External Configuration

**All URLs, passwords, security keys, API keys, tokens, and user names must be kept in `src/main/backend/application.ini`.** Nothing of this kind should be hard-coded in source files (Java, Groovy, Lisp, JavaScript, HTML, or other configuration files). Whenever such a value is found outside `application.ini`, it must be moved into `application.ini` and accessed via the API below.

**Retrieval API:** Values stored in `application.ini` are retrieved at runtime using the `getEnvironment` method on `MainServlet`, defined in `src/main/core/org/kissweb/restServer/MainServlet.java`:

```groovy
import org.kissweb.restServer.MainServlet

String apiUrl     = MainServlet.getEnvironment("ExternalApiUrl")
String apiKey     = MainServlet.getEnvironment("ExternalApiKey")
String smtpUser   = MainServlet.getEnvironment("SmtpUser")
String smtpPass   = MainServlet.getEnvironment("SmtpPassword")
```

**Rationale:**
- Centralizes secrets so they can be rotated without code changes
- Keeps credentials out of version control when `application.ini` is excluded from the repository
- Avoids duplicating values across multiple files
- Makes per-environment configuration (dev, staging, production) straightforward — only `application.ini` differs

**Categories that must live in `application.ini`:**
- URLs of external services (REST endpoints, SMTP servers, LDAP servers, third-party APIs, webhooks)
- Passwords (database, SMTP, service accounts, third-party APIs)
- Security keys, API keys, tokens, client secrets, encryption keys, signing keys
- User names / account identifiers used by the application to authenticate to external systems

### Service Pattern Example
Services follow a standard pattern as shown in `Crud.groovy`:
```groovy
class ServiceName {
    void methodName(JSONObject injson, JSONObject outjson,
                   Connection db, ProcessServlet servlet) {
        // Authentication already handled by framework
        // Process request from injson
        // Return response in outjson
    }
}
```

### Groovy Method Lookup by Argument Classes

`GroovyService.invoke/getMethod` and `GroovyClass.invoke/getMethod` resolve a method from the runtime classes of the arguments through `GroovyClass.findMethod(Class, name, Class...)`: exact `getMethod` first, then a scan of same-name, same-arity public methods where each parameter is assignable from the argument class (primitives and boxed types alike) and the most specific wins (ambiguity throws `NoSuchMethodException`). So a subclass instance (e.g. a `Connection` subclass) or an `Integer` can be passed to a base-type or `int` parameter. A `null` argument maps to `Object.class`; passing a `Class` object as an argument is a hint for the class of a null argument. Use `findMethod` for any new reflective lookup from runtime arguments instead of `Class.getMethod`.

## Development Commands

- `./bld develop` - Start both frontend and backend development servers

  `develop` (on keypress) and `stop-backend` stop Tomcat by sending the
  SHUTDOWN command directly to the configured shutdown port. If Tomcat is not
  running — e.g. it crashed or was never started — they print one clear line
  pointing at `tomcat/logs/catalina.out` instead of a SEVERE stack trace (with
  a single 2-second retry in case Tomcat was still starting).
- `./bld -v build` - Build the application (compiles all Java files including precompiled directory).
  Note: `build` also creates the **production** WAR and deploys it to the local
  tomcat as `webapps/ROOT.war`. Left in place, tomcat would re-explode that WAR
  over `ROOT` on the next startup, replacing the development tree — most visibly
  `web.xml`, whose production CORS allow-list rejects the cross-origin development
  front-end (the browser shows a CORS preflight failure on every service call).
  `develop` and `start-backend` therefore remove any stale `ROOT.war`
  (`Tasks.removeDeployedWar()`) before starting tomcat: development always runs
  from the exploded tree.
- `./bld war` - Create WAR file for deployment
- `./bld dist` - Create `work/<distName()>.zip`: a new Tomcat with the production WAR and start/stop scripts for Linux,
  macOS, and Windows; the user needs only Java. It uses the back-end port (`-bp`/`-sp` override it)
- `./bld -v unit-tests` - Build `work/KissUnitTest.jar`, a self-contained JUnit 5 console-launcher jar
  (Kiss core + precompiled + test classes + JUnit + Log4j + jakarta.servlet-api + the PostgreSQL and SQLite JDBC drivers, all unpacked and
  re-jarred together with a `Main-Class: org.junit.platform.console.ConsoleLauncher` manifest). There is
  no separate `test` task - `unit-tests` only builds the jar; run the tests with:
  ```
  java -jar work/KissUnitTest.jar --scan-class-path=work/KissUnitTest.jar
  ```
  The explicit `--scan-class-path=work/KissUnitTest.jar` argument is required. `java -jar` sets the
  running JVM's classpath to just that one jar, but a bare `--scan-class-path` (no argument) scans the
  JVM's classpath *entries* looking for directories/jars to open separately - it does not also imply
  "scan the jar this launcher is itself running from." Pointing it explicitly at the jar makes the
  launcher open and scan that jar's own classes.
- `./bld clean` - Clean build artifacts
- `./bld realclean` - Also remove downloaded jars, Tomcat, and the files unpacked from `Kiss.jar`
  (edited ones are kept and named; the next `bld` puts the rest back)
- `./bld javadoc` - Generate JavaDoc documentation

### Build System Architecture

The `bld` system is these Java files, compiled into `work/builder` by the `bld` / `bld.cmd`
bootstrap scripts:

- `src/main/core/org/kissweb/BuildUtils.java` — fully generic build utilities
  (compile, jar, download, copy, run). Contains nothing Kiss- or Tomcat-specific,
  because it is also used as part of a generic build system unrelated to Kiss.
- `src/main/core/org/kissweb/KissBuildUtils.java` — build procedures common to
  every Kiss application: the four development ports and the `-dp/-bp/-sp/-fp`
  option parsing (`consumePortOptions`), single-call port-block assignment
  (`setPortBase`), Tomcat install and port stamping
  (`installTomcat(version)`), `shutdownTomcat()`, WAR cache-busting stamping
  (`stampVersion(explodedDir)`), `getTomcatPath()`, and `stopFrontendServer()`.
- `src/main/core/org/kissweb/KissTasks.java` — the standard tasks (`develop`, `build`, `war`,
  `unit-tests`, `clean`, ...) and the libraries Kiss needs, with their versions.
- `src/main/precompiled/Tasks.java` — `class Tasks extends KissTasks`; only what is particular
  to this application (per-application; not shared). `main` is
  `new Tasks().run(args, portBase)`.

Tasks are public **instance** methods with no arguments, so an application adds a task by adding
a method, and changes one by overriding it (`super.war()` for the original); inherited tasks that
use it get the override. Other methods to override in `Tasks`:

| Method | Default |
|---|---|
| `applicationDependencies(dep)` | none; the application's own downloaded jars |
| `applicationLocalDependencies(dep)` | none; jars kept in `libs/` and compiled against |
| `databaseDrivers(dep)` | all; to choose, call `postgresql(dep)`, `sqlite(dep)`, `sqlServer(dep)`, `oracle(dep)` |
| `coreDependencies(dep)`, `testDependencies(dep)` | what Kiss needs; JUnit |
| `pomLocalJars(pom, libPath)` | the jars shipped in `libs/` |
| `frontendDirectories()` | `{""}`; the directories of the Kiss front ends, relative to `src/main/frontend` (see "Several Kiss Front Ends in One Project") |
| `showAddresses()` | prints the address of each Kiss front end; called by `develop` |
| `usesFrontend()` | true if the `index.html` of a front-end directory refers to `kiss/`; if false (also when there is no `index.html`) the Kiss front end is not unpacked, `develop` runs only the back end, and `start-frontend`/`stop-frontend` do nothing. Other files in `src/main/frontend` are still in the WAR |
| `usesBackend()` | true if there is a `src/main/backend` directory; if false the application is only a front end (see "Several Front Ends on One Back End") |
| `warName()` | `Kiss.war` |
| `distName()` | `warName()` without `.war`; the name of the zip file `dist` makes, and of the directory in it |
| `afterStage(dir)` | nothing; called when `work/exploded` has been filled |

`BuildUtils.build(args, Class, libs)` still runs static task methods; `build(args, Object, libs)`
runs instance ones.

**An application has Kiss as `libs/Kiss.jar`, not as source.** It has no `src/main/core`; the framework's
Java source is in the Kiss repository. The build uses the source if
`src/main/core/org/kissweb/KissTasks.java` exists (the Kiss repository) and the jar otherwise.
- `libs/Kiss.jar` is committed. `src/main/frontend/kiss/`, Kiss's files in `src/main/frontend/lib/`, and
  `AI/KnowledgeBase.md` are **unpacked from it by `bld`** (`KissJar`) and ignored by version control, so in a new application or after
  a fresh checkout run any `bld` task once (`./bld libs` is enough). `src/main/.kiss-manifest` records
  them. **Do not edit them in an application**; change them in Kiss. `bld` names edited ones and
  refuses a new `Kiss.jar` while there are any.
- When `Kiss.jar` changes (compared by hash), `bld` replaces the unpacked files and removes
  `work/exploded` and the classes, jars, `kiss` and `lib` in `tomcat/webapps/ROOT`.
- `src/main/WEB-INF/web-secure.xml`, `web-unsafe.xml` and `log4j2.xml`, if present, are used instead of Kiss's.
- The inline script in `index.html` must be the one of that Kiss version (the CSP pins its hash): `develop` and
  `start-backend` warn, `war` fails.
- Upgrade: from a Kiss clone, `./upgrade-kiss <app>`. New application: `./new-app <new directory>`,
  also from a Kiss clone, which it does not change; it contains the example application (`--no-frontend`: only its back end; `--no-backend`: only its front end). An application with a copy of the Kiss source: `./convert-to-jar <app>`. `./bld version` shows the version of Kiss.

**`Kiss.jar`** (`./bld jar`, in the Kiss repository) holds all of the framework: the classes
(compiled for Java 17), the Lisp support files, `log4j2.xml`, and under `META-INF/kiss` the
front-end framework (`frontend/kiss`, `frontend/lib`), `web-secure.xml`, `web-unsafe.xml`, `index.html`
and this file. Its manifest has `Kiss-Version` (build date) and `Kiss-Commit`.
`work/Kiss-sources.jar` is for debuggers and stays in the Kiss clone; keep it off the class path, where `javac` may compile
sources it finds. `ABCL` loads its Lisp files through the class loader, so they work from a jar.

When generic build functionality accumulates in `Tasks.java`, upstream it into
`KissTasks.java` (a task) or `KissBuildUtils.java` (Kiss-wide) or `BuildUtils.java` (universally generic) —
never Kiss/Tomcat-specific code into `BuildUtils.java`.

**`pom.xml` is generated.** Maven does not build Kiss; `pom.xml` only describes the
project to an IDE and to repository scanners. Because nothing exercises it, a
hand-maintained dependency list there falls behind silently, and stale entries are
still reported against the project as real. The `pom` task therefore rewrites
everything between the `BEGIN/END GENERATED DEPENDENCIES` markers from the same
`ForeignDependencies` the build downloads — **edit dependencies in `Tasks.java`
(or, for Kiss's own, `KissTasks.java`), never in `pom.xml`**. It runs as part of `libs` (so any build re-syncs it) and rewrites only
when content actually changes. Everything outside the markers, including the whole
`<build>` section, stays hand-maintained. The generic half (`MavenDependencies`,
`mavenCoordinatesFromUrl`) lives in `BuildUtils`; `KissTasks` supplies the
test-scoped artifact names and, in `pomLocalJars`, the locally supplied jars.

**Foreign dependency pruning.** `downloadAll` (`BuildUtils`) removes superseded
versions of the dependencies it manages, so changing a version
drops the old jar instead of leaving both on the classpath — where which one wins
is arbitrary and the resulting failure appears far from its cause. A file is
removed only when its artifact name is *exactly* a current dependency's, it
carries a version, and it is not the wanted file. The exact match keeps sibling
artifacts independent (`pdfbox` never matches `pdfbox-io`, `log4j-api` never
matches `log4j-core`), and files belonging to artifacts that are not dependencies
are never touched. The download cache is deliberately not pruned, so a reverted
version is restored without re-downloading.

**Exit status.** `bld` exits with 1 when a task fails or does not exist, otherwise 0.

**Deleted files.** `buildSystem()` removes from `work/exploded` what came from sources since deleted (front end, backend,
`libs`; a deleted `.java` causes a full recompile), and `develop`/`start-backend` do the same for `tomcat/webapps/ROOT`. The
build deletes only files on its own lists (`work/staged-files`, `tomcat/deployed-files`), never data made at run time; a
backend file changed in `ROOT` since it was copied is kept with a note.

**Several Front Ends on One Back End.** Each front end is a project of its own, with its own `libs/Kiss.jar`, port and WAR, and is
upgraded on its own with `upgrade-kiss`. A project without `src/main/backend` is front-end-only: `bld` unpacks the Kiss front end but
downloads no jars and uses no Tomcat; `develop` runs only the front-end server; `war` packages only the front end (`sameOriginBackend`
stays false) and warns if `SystemInfo.backendUrl` is not set; back-end tasks do nothing. Create one with `./new-app --no-backend <dir>`.
Set `developmentBackendUrl` and `backendUrl` in its `SystemInfo.js`. If its production origin differs from the back end's, add it to
`cors.allowed.origins` in the back end's `src/main/WEB-INF/web-secure.xml`; WARs on the same Tomcat as the back end are same-origin
(`backendUrl = window.location.origin` when the back end is `ROOT`). A front-end-only WAR has no Java, so `SecurityHeadersFilter` does not
run for it; the web server must add those headers.

**Several Kiss Front Ends in One Project.** An application whose Kiss front end is not `src/main/frontend` itself, or that has several
in one WAR, overrides `frontendDirectories()` in `Tasks.java`: `return new String[]{"", "admin"};` (`""` is `src/main/frontend`).
Each directory has its own `index.html`, `SystemInfo.js`, `index.js`, and `routes.js`, and `bld` unpacks `kiss/` and `lib/` into each, checks its
`index.html`, and stamps its `index.html` and `SystemInfo.js`. All else in `src/main/frontend` (e.g. a front end not made with Kiss) is
served as is and not stamped. A named directory without an `index.html` is an error. Ignore the unpacked files of each directory in version
control. The `index.js` of a front end in a subdirectory must take that subdirectory off the address of the page (`Utils.getAppUrl()`) to get
the back end's. `AppState` is shared by all front ends of one origin, so in one browser tab they share a login.

**Development port block.** All four development ports come from a single
variable at the top of `Tasks.java` — `private static final int portBase = 8000;` —
which `KissTasks.run()` passes to `setPortBase` (before
`consumePortOptions`, so the `-dp/-bp/-sp/-fp` options still override
individual ports). The block is consecutive: **frontend = portBase, backend =
portBase+1, shutdown = portBase+2, debug = portBase+3** (default 8000 →
8000/8001/8002/8003). Give each Kiss application a unique `portBase` and they
all run in development mode simultaneously without port clashes. `bld help`
shows the live values.

The front end finds the back end with no configuration:

- A page served by the front-end dev server calls the back end at **its own
  port + 1** (the block convention; see `index.js`).
- Copies served by Tomcat itself are stamped `SystemInfo.sameOriginBackend =
  true` (`KissBuildUtils.stampSameOriginBackend`, applied to the WAR staging by
  `stampVersion` and to `tomcat/webapps/ROOT` by develop/start-backend), so
  those pages call the back end at the page's own origin — this makes browsing
  the Tomcat origin directly, and any production port, work for any base. The
  source `SystemInfo.js` ships `false` and is never stamped.
- `SystemInfo.developmentBackendUrl`, when set, is used in development mode (`app-mode`), before anything else.
- `SystemInfo.backendUrl`, when set, overrides everything (split deployments,
  or when the `-fp`/`-bp` flags break the +1 convention).
- Electron (`file://`) defaults to `http://localhost:8001` (the default
  block's back end); applications with a different base set
  `SystemInfo.backendUrl`.

## Documentation System

The Kiss framework has three primary documentation vehicles:

### 1. Backend API Documentation (JavaDoc)
- Standard JavaDoc documentation for the backend Java/Groovy API
- Generated by the application programmer using: `./bld javadoc`
- Output location: `work/javadoc/`
- Documents all backend classes, methods, and services

### 2. Frontend API Documentation (JSDoc)
- Similar to JavaDoc but for JavaScript/Frontend API
- Generated by the Kiss framework developer (not the application programmer)
- Included as part of the framework's system documentation
- Output location: `manual/jsdoc/`

### 3. User Manual (TexInfo)
- Comprehensive user manual using GNU TexInfo format
- Produces both **HTML** and **PDF** output from the same source files
- Provides framework usage documentation, tutorials, and reference material

### Documentation Build Process
- Both JSDoc and the User Manual are generated from the `manual/` directory
- A standard `Makefile` orchestrates the documentation build process
- To build documentation, run `make` from the `manual/` directory

### Directory Structure
```
manual/
├── Makefile          # Orchestrates JSDoc and TexInfo builds
├── jsdoc/            # Generated frontend API documentation
├── *.texi            # TexInfo source files for user manual
└── (output files)    # Generated HTML and PDF manual
```

## System Integration

### Executing System Commands
- Use `org.kissweb.BuildUtils.runShell()` to execute system commands
- The method waits for command completion (synchronous)
- Example for database export/import:
  ```groovy
  import org.kissweb.BuildUtils
  String cmd = "pg_dump -h localhost -U user -d dbname -f output.sql"
  String exportCmd = "export PGPASSWORD=password && " + cmd
  BuildUtils.runShell(exportCmd)
  ```

### Connection Pool Sizing

Pool sizes are derived from **`MaxWorkerThreads`**, not from the CPU count, and default to:

| Setting | Default | Meaning |
|---|---|---|
| `DatabaseMinPoolSize` | 1 | permanent floor, held open even while idle |
| `DatabaseInitialPoolSize` | = minimum | opened at startup |
| `DatabaseMaxPoolSize` | `MaxWorkerThreads + 5` | ceiling |
| `DatabaseAcquireIncrement` | 2 | connections added at a time when growing |

**`DatabaseMaxPoolSize` override precedence.** Three levels, highest first: the
`DatabaseMaxPoolSize` application.ini setting; the `db.maxPoolSize` JVM system
property; the calculated `MaxWorkerThreads + 5` default. The ini setting is read
first, so the system property (and the calculated default) is only evaluated when
the ini key is absent or unparseable -- not on every startup. A malformed integer
at either level (the ini value or the system property) logs a WARN naming the key
and the rejected value and falls back to the next level down; it never prevents
startup.

**Why worker threads and not cores.** `QueueManager` runs a fixed thread pool of
`MaxWorkerThreads`, and each in-flight service holds exactly one connection for its
duration. That is the real ceiling on simultaneous checkouts — a pool larger than it
contains connections no request can ever check out.

Sizing from CPU count is wrong twice over: it over-provisions badly on a many-core
machine, and it derives a limit on a **shared** resource — the database server's
`max_connections` — from a property of one client. Two applications each sizing
themselves that way will sum past the server's limit without either knowing the other
exists. PostgreSQL's default `max_connections` is 100, of which 3 are reserved for
superusers, so two such applications on one 32-core host cannot both start.

**`minPoolSize` is the value that matters most for a shared server.** `maxPoolSize` is
only reached under load, but the minimum is a permanent floor held open while the
application sits idle. Keeping it at 1 means the pool grows on demand and shrinks back
after `DatabaseMaxIdleTime`, costing one connect on the first request after a quiet
period and nothing else.

**Startup advisory.** When the database is PostgreSQL, the framework reads the server's
`max_connections` at startup and logs a `WARN` if this application's `DatabaseMaxPoolSize`
is 25% or more of it. No per-application formula can prevent several applications from
collectively exhausting a shared server, because each sizes itself in isolation; the
framework can at least say so on the day the configuration is set rather than leaving it
to be discovered when some other application mysteriously cannot connect. The check is
advisory — a server that will not answer never prevents startup.

### Database Connection Settings
- Access database configuration via `MainServlet.getEnvironment()`:
  ```groovy
  import org.kissweb.restServer.MainServlet
  String dbHost = MainServlet.getEnvironment("DatabaseHost") ?: "localhost"
  String dbName = MainServlet.getEnvironment("DatabaseName")
  String dbUser = MainServlet.getEnvironment("DatabaseUser")
  String dbPassword = MainServlet.getEnvironment("DatabasePassword")
  ```
- These values come from `application.ini` configuration

### PostgreSQL Password File (`~/.pgpass`)

When `DatabaseType` is PostgreSQL (case-insensitive), `MainServlet.makeDatabaseConnection()` obtains host, port,
database, user and password from `org.kissweb.database.DbConnectionSettings.resolve(type, host, port, database, user, password)`,
which consults the libpq password file (`org.kissweb.database.PgPassFile`). Every other type is returned exactly as
stated and the file is never read. `getEnvironment("Database*")` still returns only what application.ini states.

- **File**: env `PGPASSFILE`, else `~/.pgpass` (JVM user's home) on Unix, `%APPDATA%\postgresql\pgpass.conf` on Windows.
  Lines `host:port:database:user:password`; `#` comments, blank and malformed lines skipped; a lone `*` in any of the
  first four fields matches anything (`\*` is literal); `\:` and `\\` are escapes everywhere; the password is the rest
  of the line. Matching is exact, case-sensitive. On POSIX a file with group/other permissions is ignored with one WARN
  per file per JVM. Missing/unreadable file is a silent no-match. Passwords are never logged.
- **Known elements** are those application.ini states (blank/absent = unknown; no default is applied before matching).
  **Candidates** are lines consistent with every known element. All four known: first candidate wins (libpq). Otherwise:
  candidates identical on every unknown element (a `*` and a literal differ) -> first wins; else the unique candidate with
  the most literal fields; else ambiguous: one WARN, nothing taken from the file.
- Unknown elements are filled from the chosen line's literal fields only; then host defaults to `localhost`, port to 5432.
  A database or user still missing (or a non-numeric port) logs one ERROR and throws `DbConnectionSettings.IncompleteException`
  (an `SQLException`), which `makeDatabaseConnection()`'s callers already treat as a failed database configuration (FATAL banner,
  deployment aborted). A PostgreSQL type with a blank `DatabaseName` that the file cannot supply still means "no database",
  as without the file.
- **Password order**: the chosen line's non-blank password wins; `DatabasePassword` is used only when the file supplies none;
  blank with everything else present is allowed. Consequence: a server whose application-server user has a matching
  `~/.pgpass` entry connects with that entry's password, not application.ini's. (application.ini may ship inside the WAR and
  be replaced by every update; the file is the administrator's own.)
- A password/user taken from the file is URL-encoded in the JDBC URL (`urlUser()`/`urlPassword()`); values from
  application.ini are used verbatim as before.
- Test seam: `PgPassFile.fileOverride` (package-private). Tests: `src/test/core/org/kissweb/database/`.

Note: The `bld` script automatically compiles:
1. Core framework files (`src/main/core/`)
2. Precompiled utilities (`src/main/precompiled/`)
3. Test files (`src/test/core/`)
All compiled classes go to `work/exploded/WEB-INF/classes/`

## Development Environment

### URLs
- **Frontend (Development):** http://localhost:8000 (portBase)
- **Backend (Development):** http://localhost:8001 (portBase+1)
- **Backend Log:** tomcat/logs/catalina.out

These are the defaults of the development port block (`portBase = 8000` in
`Tasks.java`; see "Build System Architecture").

### Hot Reload
- **Dynamic loading is limited to `src/main/backend/`** — Kiss does NOT dynamically load all source files. Only files under `src/main/backend/` are detected, compiled, and reloaded while the server is running.
- Backend services (Java/Groovy/Lisp) under `src/main/backend/` auto-compile on change
- Files under `src/main/core/` (framework code) and `src/main/precompiled/` (shared utilities) are compiled by `./bld` and require a server restart to pick up changes
- Frontend files (under `src/main/frontend/`) are served as static assets — changes are immediately reflected on browser reload, but this is not "dynamic loading" by the server
- Both backend services and frontend code can be changed while the system is running, subject to the scope above

## Key Libraries

### Backend Dependencies
- Groovy - dynamic language support
- C3P0 - database connection pooling (requires a matching mchange-commons-java; see "Foreign dependency pruning")
- Log4j 2.x - logging
- PDFBox - PDF generation
- Database drivers for PostgreSQL, MySQL, SQLite, MS SQL, Oracle

Versions are declared in `src/main/core/org/kissweb/KissTasks.java` (the single source of truth);
an application's own libraries in its `Tasks.java`.

### Frontend Dependencies
- AG-Grid Community - Data grid component
- CKEditor - Rich text editor

The frontend does not ship jQuery.

## Authentication & Security

- Built-in session management
- Automatic authentication checking before service methods
- Configurable user inactivity timeout
- UUID-based session tracking

### Service-Side Authentication (the "service decides" pattern)

By default every web-service method is authenticated **before** it is dispatched: an invalid/expired session returns the standard "not logged in" response (`_ErrorCode = 2`) and the service never runs.

The same holds with no database and without `RequireAuthentication = true`: any user name and password can log in, but a call without a session is refused.

A method registered with `MainServlet.allowWithoutAuthentication("package/Class", "method")` (called from `KissInit.groovy`) instead runs **whether or not** the caller is logged in — the "call the service first, then let it decide" model. Inside such a service (signature `(JSONObject in, JSONObject out, Connection db, ProcessServlet servlet)`), use these `ProcessServlet` helpers:

| Method | Behavior |
|---|---|
| `servlet.isLoggedIn()` | `true` if a valid session is attached to this request — branch on it to do one thing when logged in, another when not |
| `servlet.getUserData()` | the `UserData` for the session, or `null` when not logged in |
| `servlet.getUserData(key)` | a per-session value, or `null` when the key is absent **or** not logged in (null-safe) |
| `servlet.requireLogin()` | abort the call with the standard `_ErrorCode = 2` response when not logged in (so the front-end routes to login); a no-op when logged in |

`requireLogin()` throws `org.kissweb.restServer.LoginRequiredException`; the framework detects it (in `errorReturn`, walking the cause chain) and converts it to the same `_ErrorCode = 2` response a normally-protected method produces — so it works uniformly across Groovy, Java, compiled-Java, and Lisp services without any per-runner code.

The front-end completes the loop: any `_ErrorCode = 2` triggers `Server.logout(true)`, which clears `AppState` and routes to `/login` **carrying the current location as the `return`** — so after re-authenticating, the user lands back on the page they were on (session-expiry resume). An intentional logout (`Server.logout()`) goes to `/login` without a return. See [Client-Side Routing](#client-side-routing-router).

### Per-Request Connection Preparation (RequestConnectionPreparer)

`org.kissweb.restServer.RequestConnectionPreparer` is an application-registered
hook for preparing each REST request's database connection. Register with
`MainServlet.setRequestConnectionPreparer(...)` (typically from
`KissInit.groovy`). `prepare(db, userData)` runs after authentication and
before the service method (userData is null for allowed-without-authentication
calls with no session); if it throws, the request aborts before any service
code runs (fail-closed). `release(db)` runs when the request connection is
closed, before it returns to the pool, to clear any per-connection state.
Typical use: multi-tenant applications selecting a per-tenant schema (e.g.
PostgreSQL `search_path`) so every web service stays tenant-neutral.
Connections obtained outside the request path (cron, `openNewConnection`) are
not passed to `prepare`.

### Per-Request Authorization (RequestAuthorizer)

`org.kissweb.restServer.RequestAuthorizer` is an application-registered hook that decides whether a caller may
invoke a service method. Register with `MainServlet.setRequestAuthorizer(...)` in `KissInit.groovy`.
`authorize(db, userData, className, method)` runs after authentication and the `RequestConnectionPreparer`, before
every `/rest` service method; if it throws, the method never runs and the exception's message goes to the caller.
With none registered, every authenticated user may call every method. `userData` is null for
allowed-without-authentication calls with no session; `db` is null with no database. Names are as the client sent
them, so list what is allowed, not what is forbidden. `Login`/`Logout`/`LoginRequired` and other servlets do not reach it.

**Server-restart detection (boot id).** Sessions live in the in-memory `UserCache`, so a back-end restart invalidates them all — but the *client's* token persists in `AppState`, so without help the browser would resume onto a dead session. To prevent that, `MainServlet.getBootId()` returns a UUID generated once per server start; it's included in every response as `_BootId`. The front-end records it at login (`Server.setBootId` from the `Login` response) and, at startup before routing, `Server.verifyServerInstance()` makes one unauthenticated `LoginRequired` call and compares: if the boot id changed, the back end was restarted, so it clears the persisted session and forces a clean re-login (no resume) with a "server was restarted" notice. A restart while the app is open is caught on the next call by the normal `_ErrorCode = 2` path, which logs the user out — and **logout performs a full page reload** of a fresh `index.html` (`Server.logout`), not an in-app re-login. Since a redeploy invalidates the session (routing an open tab through logout) and the reload re-boots on the cache-busted assets (see [Cache Busting](#cache-busting-force-refresh-every-file-on-upgrade)), a long-open tab can never keep running **stale front-end code** against a freshly deployed back end — it picks up the new release automatically. This needs no restart *detection* on the runtime path: reloading on every logout is harmless because cache-busting re-downloads only when `app-version` actually changed (an unchanged release just re-boots from cache), and the reload carries any session-expiry resume target into the login route.

### CORS and Reverse Proxies (web-secure.xml / web-unsafe.xml)

Kiss ships two web.xml variants in `src/main/core/WEB-INF/`:
- `web-unsafe.xml` — deployed by `buildSystem()` for development; `cors.allowed.origins = *` (needed because the dev frontend `:8000` and backend `:8001` are different origins)
- `web-secure.xml` — swapped in by `./bld war` for the production WAR; keeps a localhost-only allow-list (`http://localhost:8000,http://localhost:63342`)

**No per-deployment CORS configuration is needed in production.** In the normal single-WAR deployment, frontend and backend are same-origin. Browsers still send an `Origin` header on every POST (the Fetch spec attaches it to all non-GET requests, even same-origin ones), so Tomcat's CorsFilter engages — but it classifies the request as NOT_CORS via `RequestUtil.isSameOrigin()` and never consults the allow-list. The localhost allow-list in `web-secure.xml` is therefore harmless in production; it only blocks genuinely foreign origins.

**TLS-terminating reverse proxies would break same-origin detection** — the proxy forwards over plain http, so Tomcat would believe the scheme is http while the browser's `Origin` says https; the mismatch misclassifies every API call as cross-origin and CorsFilter returns 403. For this reason `web-secure.xml` includes Tomcat's `RemoteIpFilter`, mapped BEFORE the CorsFilter, with `protocolHeader = X-Forwarded-Proto`. It restores the original scheme/port and trusts the header only from loopback/private (RFC 1918) source addresses (the `internalProxies` default), so outside clients cannot spoof it. The proxy must send `X-Forwarded-Proto` and pass `Host` through — standard reverse-proxy practice. Deployments not behind a proxy are unaffected.

**Split deployments are the one true cross-origin case.** If the frontend is served from a different origin than the backend (`SystemInfo.backendUrl` set), the frontend origin must be added to `cors.allowed.origins` in the application's own copy, `src/main/WEB-INF/web-secure.xml` — no same-origin bypass can apply there.

There is no `application.ini` key for CORS origins. Scheme/port recovery behind a proxy is handled by `RemoteIpFilter` automatically, so the only case needing configuration is the split deployment above.

### Crypto, Hashing, and MACs — which class to use

Kiss provides four separate, flatly-namespaced classes for everything crypto-shaped, deliberately kept
distinct rather than merged behind one facade (a facade would put a reversible-encryption call and a
one-way-hash call one method name apart, which is exactly the ambiguity that invites misuse - e.g.
someone "just encrypting a password reversibly"). Pick by what you actually need:

| Need | Use |
|---|---|
| Recover the original value later (reversible) | `org.kissweb.Crypto` |
| Store a user's password (never recoverable) | `org.kissweb.PasswordHash` |
| A plain content fingerprint/digest, no secret key | `org.kissweb.Hash` |
| A keyed digest/MAC, or a deterministic "blind index" for equality search over an encrypted column | `org.kissweb.Hmac` |

Two small shared utilities support all four: `org.kissweb.ConstantTime` (timing-safe byte-array
comparison) and `org.kissweb.RandomUtil` (shared `SecureRandom`-backed helpers).

### Reversible Encryption (org.kissweb.Crypto)

`org.kissweb.Crypto` is the framework utility for reversible encryption of strings and byte arrays — data that a legitimate caller must later be able to recover in plaintext (e.g. a value another system needs verbatim). It is the wrong tool for passwords; use `org.kissweb.PasswordHash` for those (see below), since passwords must never be recoverable.

**Algorithm.** AES-GCM (`AES/GCM/NoPadding`), an authenticated cipher (AEAD): every ciphertext carries a 128-bit integrity tag, so tampering or corruption is detected on decrypt rather than silently producing garbage plaintext. Each encrypt call generates a fresh random 12-byte nonce from `SecureRandom` — nonces are never reused, which GCM requires for its security guarantees. Per-value non-determinism (the same plaintext encrypting to different ciphertext each time) comes solely from this nonce, regardless of which key-sourcing path below is used.

**Two ways to supply the key:**
- **Password-based** (`new Crypto(password)`, `Crypto.deriveOnce(password, salt)`): the AES key is derived from a human-choosable password (and optional salt) via `PBKDF2WithHmacSHA256` (65,536 iterations, 256-bit derived key) — container format `VERSION_1`. PBKDF2 exists to slow down brute-forcing a *low-entropy* secret; it makes sense for an actual password, not for a machine-generated key.
- **Raw key** (`Crypto.fromKey(byte[])`, `Crypto.fromKeyBase64(String)`): the caller supplies an already high-entropy 256-bit key directly — no PBKDF2, no salt, no per-call KDF cost — container format `VERSION_2`. **This is the recommended path for bulk/high-volume field encryption** (e.g. a master key sourced once from `application.ini` and reused for many rows): applying PBKDF2 to a key that already has nothing for it to usefully slow down only adds latency, and doing it *per row* rather than once is the single most common misuse of this class in practice. Use `Crypto.generateKey()` / `Crypto.generateKeyBase64()` to provision a fresh key. A `VERSION_2` value can only be decrypted by a `fromKey`/`fromKeyBase64`-constructed instance (a password-based instance throws `IllegalStateException`, since there is no password/derivation involved).

**Key-derivation caching.** For password-based instances, the PBKDF2-derived key for a given (password, salt) pair is computed at most once per instance and memoized for every later encrypt/decrypt call with that same salt — no construction path re-derives the key on every call. `Crypto.deriveOnce(password, salt)` additionally computes that derivation *eagerly*, at construction, rather than lazily on first use — useful when a caller wants the one-time PBKDF2 cost to land at a predictable point (e.g. once at the start of a batch) rather than on whichever row happens to run first. Its output is byte-for-byte `VERSION_1`-compatible with (and decryptable by) a plain `new Crypto(password)` instance — it changes only *when* PBKDF2 runs, not the format or the key. A caller who can instead source a genuinely high-entropy key should prefer `fromKey`, which removes the PBKDF2 cost entirely rather than just relocating it.

**`DEFAULT_KDF_SALT` fallback.** When a password-based encrypt/decrypt call supplies no salt, PBKDF2 (which requires a non-empty salt) falls back to a fixed, built-in salt. This remains fully supported for decryption and is unaffected by anything above, but it is a **compatibility fallback for pre-existing callers only** — new code should supply an explicit salt, or (better) a per-value random salt via `encryptWithRandomSalt`, or (better still) use `fromKey`/`fromKeyBase64` where salt/KDF do not apply at all. The first time any `Crypto` instance in a JVM falls back to `DEFAULT_KDF_SALT`, a one-time `WARN` is logged (Log4j) as a nudge to migrate — it never throws and never changes what gets decrypted.

**Self-describing versioned container.** Every value produced by the current format encodes everything decryption needs: `MAGIC(8) | VERSION(1) | saltLen(2) | salt | nonce(12) | ciphertext+tag`. String outputs are additionally prefixed `$KC1$` and Base64-encoded; byte-array outputs carry the same container with a leading `0x00` magic byte. `VERSION_1` (password/PBKDF2) and `VERSION_2` (raw key, `saltLen` always 0) share this same envelope shape; the versioning leaves room for the container format to evolve further without breaking data already at rest.

**Reads a second, older container format.** Decryption also accepts values in an older format — plain `AES/ECB/PKCS5Padding` with a salt+password key derivation — detected by the absence of the `$KC1$` prefix / magic bytes, in which case decryption falls back to that path. This is a read-only capability: every encryption produces one of the AES-GCM formats above, and there is no way to select the older one. A `VERSION_2` (`fromKey`/`fromKeyBase64`) value requires a Kiss build that supports raw-key mode.

**API:**

| Method | Description |
|---|---|
| `new Crypto(String password)` | Password-based instance (throws if null/empty); PBKDF2-derived key, `VERSION_1` |
| `Crypto.deriveOnce(String password, String salt)` | Same as above, but the PBKDF2 derivation for `salt` runs immediately at construction instead of lazily |
| `Crypto.fromKey(byte[] key256)` / `Crypto.fromKeyBase64(String base64Key256)` | Raw-key instance, no PBKDF2/salt, `VERSION_2`; key must be exactly 256 bits (32 bytes) |
| `Crypto.generateKey()` / `Crypto.generateKeyBase64()` | Generate a fresh random 256-bit key, for provisioning a `fromKey` master key |
| `String encrypt(String valueToEnc)` / `String encrypt(String salt, String valueToEnc)` | Encrypt a string, no salt or caller-supplied salt (ignored in raw-key mode); returns Base64 |
| `String encryptWithRandomSalt(String valueToEnc)` | Encrypt a string with a fresh random salt embedded in the output (recommended when no natural salt exists) |
| `String decrypt(String encryptedValue)` / `String decrypt(String salt, String encryptedValue)` / `String decryptWithRandomSalt(String encryptedValue)` | Corresponding decrypt calls (must match how the value was encrypted) |
| `byte[] encrypt(byte[] valueToEnc)` / `byte[] encrypt(String salt, byte[] valueToEnc)` / `byte[] encryptWithRandomSalt(byte[] valueToEnc)` | Byte-array equivalents |
| `byte[] decrypt(byte[] encryptedValue)` / `byte[] decrypt(String salt, byte[] encryptedValue)` / `byte[] decryptWithRandomSalt(byte[] encryptedValue)` | Byte-array equivalents |

A single `Crypto` instance is safe to share/reuse across threads (each call creates its own `Cipher`; the key-derivation cache is a `ConcurrentHashMap`).

**Usage:**
```java
import org.kissweb.Crypto

// Password-based (low-volume / human passphrase)
Crypto crypto = new Crypto(masterKeyFromApplicationIni)   // never hardcode the password/key
String enc = crypto.encryptWithRandomSalt(plainTextValue)  // store 'enc'
String plain = crypto.decryptWithRandomSalt(enc)           // recover later

// Raw key (recommended for bulk/high-volume field encryption)
String key = Crypto.generateKeyBase64()          // provision once, store in application.ini
Crypto fast = Crypto.fromKeyBase64(keyFromApplicationIni)
String enc2 = fast.encryptWithRandomSalt(plainTextValue)
String plain2 = fast.decryptWithRandomSalt(enc2)
```

The password/key passed to `Crypto` is itself a secret and must come from `application.ini` (see "Secrets and External Configuration" above), never a literal in source.

### Password Storage (org.kissweb.PasswordHash)

`org.kissweb.PasswordHash` is the framework utility for storing user passwords. Passwords must be stored using this class — never as plain text, and never with reversible encryption.

**Hashed, not encrypted.** Passwords are hashed one-way with PBKDF2-HMAC-SHA256 (600,000 iterations, the OWASP 2023 floor) and a random per-password salt. There is intentionally no way to recover the original password; authentication only ever *verifies* a candidate, in constant time via `org.kissweb.ConstantTime`. (For reversible encryption of arbitrary data, use `org.kissweb.Crypto` instead — it is the wrong tool for passwords.) PBKDF2-HMAC-SHA256 is the framework's only supported algorithm, so that Kiss stays dependency-free (pure JDK) for every application — which is why Argon2id is not offered. `needsRehash` below is nonetheless structured so a second, stronger algorithm can be added as an additional recognized prefix without changing any caller-visible signature.

**API (all static):**

| Method | Description |
|---|---|
| `String hash(String password)` | Hash a plain-text password for storage |
| `boolean verify(String password, String stored)` | Constant-time verify a candidate against a stored hash |
| `boolean isHashed(String stored)` | True if a stored value is in the PasswordHash format (vs. a legacy/plain value) |
| `boolean needsRehash(String stored)` | True if `stored` should be re-hashed and re-saved (e.g. it was hashed at a lower iteration count than the current default, or isn't even in this format at all) |

**Stored format** is a self-describing string so the work factor can be raised over time without invalidating existing hashes:
```
pbkdf2$<iterations>$<Base64(salt)>$<Base64(hash)>
```
Defaults: 600,000 iterations, 16-byte salt, 256-bit derived key. The encoded value is ~80 characters, so the storage column must be at least `varchar(255)`.

**Usage — the standard "verify, then opportunistically rehash" pattern:**
```groovy
import org.kissweb.PasswordHash

// When setting or changing a password:
rec.set("user_password", PasswordHash.hash(plainTextPassword))

// When authenticating:
boolean ok = PasswordHash.verify(enteredPassword, rec.getString("user_password"))
if (ok && PasswordHash.needsRehash(rec.getString("user_password")))
    rec.set("user_password", PasswordHash.hash(enteredPassword))   // upgrade the work factor in place
```
`needsRehash` lets every stored password gradually migrate up to the current work factor as users log in successfully, with no bulk migration required.

### General-Purpose Hashing (org.kissweb.Hash)

`org.kissweb.Hash` provides unkeyed cryptographic digests — SHA-256/384/512 and their SHA-3
counterparts — for content fingerprints, dedup/change detection, checksums, and cache keys, where the
input is not secret and speed is a feature, not a liability. Pure JDK: `MessageDigest` has supported
SHA-3 natively since Java 9, so no external dependency is needed for any algorithm here. **Never use
`Hash` for passwords** (use `PasswordHash`) **or for anything needing a secret key/proof-of-origin**
(use `Hmac`) — a plain digest has neither property.

**API (all static):** for each of `sha256`/`sha384`/`sha512`/`sha3_256`/`sha3_512`, three forms exist —
`byte[] <algo>(byte[] data)` / `<algo>(String data)` (UTF-8), `String <algo>Hex(...)` (lowercase hex),
and `String <algo>Base64(...)` (standard Base64) — plus streaming/file helpers:

| Method | Description |
|---|---|
| `hash(InputStream in, String algorithm)` | Digest a stream in fixed-size chunks (does not load the whole input into memory); caller closes the stream |
| `hashFile(File file, String algorithm)` / `hashFileHex(File file, String algorithm)` | Digest a file's content, streamed |

**Usage:**
```java
import org.kissweb.Hash

byte[] digest = Hash.sha256("some content")
String hex     = Hash.sha256Hex("some content")
String b64     = Hash.sha256Base64("some content")
String fileSha = Hash.hashFileHex(new File("upload.bin"), "SHA-256")
```

### Keyed Digests / HMAC and the Blind-Index Pattern (org.kissweb.Hmac)

`org.kissweb.Hmac` provides HMAC-SHA256/384/512 (pure JDK, `javax.crypto.Mac` — no dependency). Unlike
`Hash`, every digest here is parameterized by a secret key: only someone holding the key can produce or
verify a matching tag for a given message. API shape mirrors `Hash`: `byte[] hmacSha256(byte[] key,
byte[]|String message)` plus `hmacSha256Hex`/`hmacSha256Base64` (and the `384`/`512` variants). SHA-256
is the default/recommended algorithm for new work; 384/512 are available when needed.

**The blind-index pattern.** `Crypto`'s AES-GCM is deliberately non-deterministic (a fresh random nonce
every call), which is exactly what makes it safe — but it also means `WHERE encrypted_column = ?` cannot
work directly against it. A **blind index** restores equality lookup: store a deterministic, keyed HMAC
of the (normalized) plaintext alongside the encrypted column, and query against that instead:
```java
// write path
row.encryptedValue = Crypto.fromKey(fieldEncryptionKey).encryptWithRandomSalt(value)   // reversible, for display/export
row.blindIndex      = Hmac.hmacSha256Hex(fieldIndexKey, normalize(value))              // deterministic, for lookup only

// read path — an indexed equality lookup with no decryption of any row
String candidateIndex = Hmac.hmacSha256Hex(fieldIndexKey, normalize(candidateValue))
// ... SELECT ... WHERE blind_index = candidateIndex ...
```
Two responsibilities stay with the caller, not `Hmac`, because they are application/data-shape decisions:
- **Key separation** — `fieldIndexKey` must be a *different* key from `fieldEncryptionKey`. Never reuse
  one secret for two primitives; each is its own `application.ini` entry.
- **Normalization** — normalize the plaintext before hashing (trim whitespace, strip punctuation, fix
  case, etc., as appropriate) so formatting variance doesn't defeat equality lookup. What "normalized"
  means is inherently specific to the value being indexed.

**Usage:**
```java
import org.kissweb.Hmac

byte[] mac = Hmac.hmacSha256(secretKey, "message to authenticate")
String hex = Hmac.hmacSha256Hex(secretKey, "message to authenticate")
```

### Constant-Time Comparison (org.kissweb.ConstantTime) and Shared Randomness (org.kissweb.RandomUtil)

`org.kissweb.ConstantTime.equals(byte[] a, byte[] b)` compares two byte arrays without an early return on
the first differing byte, so its running time depends only on array length, not content — use it (rather
than `Arrays.equals`/`String.equals`) whenever comparing a MAC, hash, or blind-index value against an
expected value. `PasswordHash` uses it internally for hash verification.

`org.kissweb.RandomUtil` provides `randomBytes(int n)` and `randomAlphaNumeric(int len)` backed by one
shared `SecureRandom` instance, so new code needing random key material or tokens has one obvious place
to get it rather than instantiating another `SecureRandom`.

### Sanitizing Untrusted HTML (`org.kissweb.HtmlSanitizer`)

`HtmlSanitizer.clean(String)` is an allow-list HTML cleaner for rich text entered by one user and shown to
others (`innerHTML`-safe; `null` -> `""`). Output is rebuilt from the allow-list (a, b, strong, i, em, u, p,
br, ul, ol, li, h1-h4, span, div, blockquote, hr, small, sub, sup, table, thead, tbody, tr, th, td): every
attribute is dropped except a link's `href` (http, https or mailto only, checked after removing whitespace and
control characters; the link gets `target="_blank" rel="noopener noreferrer"`) and one/two-digit
`colspan`/`rowspan` on th/td. script, style, iframe, object, embed, form, textarea, select, button, noscript,
template, svg and math are dropped with their content; other unknown tags are dropped but their text is
kept; comments/doctype/processing instructions are dropped; stray `<` and `>` are escaped; entities pass
through. `HtmlSanitizer.text(String)` returns the visible plain text of the cleaned HTML (not HTML; never for
`innerHTML`). Use it server-side before storing or sending user-entered HTML; no Kiss front-end counterpart.
Tests: `HtmlSanitizerTest`. Book: Utility Classes chapter, section HtmlSanitizer.

### Reading CSV Columns by Header Name (`org.kissweb.DelimitedFileReader`)

After `readHeader()`, fields are read by title (`getString/getInt/getDouble/getDate(name)`). By default titles
match case-insensitively only. Opt-in facilities for robust matching of user-supplied files:

- `setNormalizeHeaders(true)` - also ignore white space, hyphens, underscores, and non-printable characters
  (e.g. a UTF-8 BOM on the first title). Applies to every by-name getter, `hasHeader`, `checkHeaders`, aliases.
- `addAlias("Company Name", "Company", "Account Name")` - a logical name with alternate acceptable titles; the
  logical name itself is tried first. Works through all by-name getters. Order relative to `readHeader()` is free.
- `missingHeaders(names...)` returns every missing logical name; `requireHeaders(names...)` throws
  `IllegalArgumentException` listing all of them. `getColumnIndex(name)` returns the index or -1.
- `getDuplicateHeaders()` returns one entry per set of file columns that resolve to the same logical column
  (equal titles, or titles of the same alias group). When duplicates exist the last column wins a lookup, so
  check this when ambiguity matters.

Typical use: set normalization and aliases, `readHeader()`, `requireHeaders(...)`, then loop `nextLine()`.

### CSV Import Framework (`org.kissweb.DelimitedFileImport`)

Persistence-agnostic base class for importing a CSV file; built on `DelimitedFileReader` (normalized headers + aliases).
It never touches a database, logger, or web path - the subclass and hooks do.

- Subclass implements `initColumns()` (calls `addColumn(name, required, aliases...)` or the fluent `addColumn(name)`; both return the
  column's `Column` declaration, which callers may ignore), `checkRow(rowNum)`, `parseRow(rowNum)`.
  Helpers: `getString(name)`, `columnHasData(name)`, `colExists(name)`, `getFileColumns()`, `fixNum(s)`; reader is `df`.
- `run()` (never throws) validates the header (missing required, duplicate, nothing recognized), runs the check pass
  over all rows, and only if there are zero errors runs the parse pass; in `FULL_MODE` it then calls `deactivateMissing()`.
  Errors are prefixed with the 1-based data row number. `addWarning` does not stop the import.
- **Check without importing: `List<String> check()`.** Header validation + every line readable + `checkRow(n)` for every
  data row; writes nothing (no `parseRow`/`commitBatch`/`deactivateMissing`/`onFinish`). For accepting or refusing a file
  before any import starts (e.g. an upload handler). Returns ALL problems, no cap; empty = importable. Row problems are
  `"Row n: ..."` (n counts data rows, blank lines skipped, title line excluded). The header rules are the single
  `readHeader()` implementation `run()` also uses; the subclass's existing `checkRow(int)` is the per-row hook (no second rule
  set). File-level wording (user-facing): `The file is missing its first line of column titles.`, `The file is missing the
  required column "X".` (one per column), `The file has no recognizable columns.`, `Duplicate column titles (A, B); each
  column may appear only once, even under a different accepted name.`, `Row n could not be read: msg` (continues),
  `The file could not be read after row n: msg` (I/O; stops). No title line / missing required column / no recognizable
  column is reported ALONE (`checkHeader`/`checkRow` not called); a duplicate title is reported and rows are STILL checked.
  An exception from `initColumns`/`checkHeader`/`checkRow` propagates out of `check()` (file closed), it is not a "problem".
- `runChecked()` (never throws) = `check()`'s check phase (same problems, same wording) then, only if clean, the parse pass
  exactly as in `run()`. `run()` keeps its original technical wording (`import file is missing required column X`...) and
  still stops at the first header problem; do not "unify" the two wordings (existing callers/tests depend on `run()`'s).
- `checkHeader()` hook (no-op default): called once by `run()`, `runChecked()` and `check()` after the title line is accepted
  and before the first row is checked; the reader is still on the title line (`df.getString(i)` = title i). Use it to prepare
  per-file state `checkRow` needs and to report title problems with `addError` (no row prefix).
- **The file's own titles** (all `protected`, available from the moment the title line is read: in `checkHeader()`, `checkRow`
  and `parseRow` under `run()`, `runChecked()` and `check()` alike; empty before then and for a file with no title line, and
  filled even when the header is rejected; unmodifiable; unchanged by the parse pass's re-read of the title line):
  - `List<String> getFileColumnTitles()` - EVERY column of the title line, by file column index (element i = `df.getString(i)`
    on a data row): trimmed by the reader and otherwise exactly as in the file (case, inner spaces, hyphens, a BOM are kept);
    an empty title is `""`, so indexes stay aligned. (`getFileColumns()` is only the declared columns that are present.)
  - `String getFileColumnTitle(String name)` - the file's own title for a declared column (found by name or alias, so it may be
    the alias); `""` if the file lacks it or the name is not declared.
  - `List<String> getUnknownColumns()` / `List<Integer> getUnknownColumnIndexes()` - the columns no declared column reads: titles
    (original text, file order, a sub-list of `getFileColumnTitles()`) and the parallel zero-based file column indexes. "Reads" =
    the index the reader resolves a declared name to (`df.getColumnIndex`), i.e. the one resolution the header validation and
    `getString(name)` use, so case/white space/hyphens/underscores/non-printables are ignored and aliases count; no second
    matching implementation exists. Empty titles are omitted. With two columns for one declared column (a duplicate-title
    problem) only the column a by-name lookup reads is recognized; the other is listed as unknown too. The value of an
    unknown column in the current row is `df.getString(index)` (trimmed, `""` past the end of a short row); `getUnknownString(index)` is the same with the rules of
    `unknownColumnRules()` applied (below). Compare titles
    with `colExists`/`df.getColumnIndex`, not by comparing `getFileColumnTitles()` text.
- An instance is single-use: `check()` consumes it (file closed). Import after a clean check on a NEW instance, or use
  `runChecked()`. A second `check()` throws `IllegalStateException`; a second `run()`/`runChecked()` returns an error `Result`.
- Modes: `APPEND_MODE`, `UPDATE_MODE`, `FULL_MODE` (field `mode`). Counters `recordsAdded/Updated/Deactivated` are
  incremented by the subclass; `rowsRead` by the base.
- No-op hooks: `commitBatch()` (every `setBatchSize(n)` rows, default 20, and at the end of the parse pass),
  `onFinish(Result)`, `onFailure(Throwable)`, `log(level, msg)`. `setLogPath(path)` makes Kiss write
  `Result.getSummary()` to that file with plain java.io; the caller computes any URL.
- **Declarative column rules** (`DelimitedFileImport.Column`, chained onto `addColumn(...)` in `initColumns()`). No database needed;
  every rule runs automatically once per data row in `check()`, the check phase of `runChecked()` and the check pass of `run()`,
  BEFORE `checkRow(n)` (which is still called for a row that broke a rule). Every broken rule is a row error `"Row n: ..."`, in file
  (left-to-right) order, nothing capped. Messages name the column by the FILE's own title (`getFileColumnTitle`, so an alias if the
  file used it) in double quotes. A rule applies only to a column the file has. A blank cell is valid unless `notBlank()`, and a blank
  skips the length/number/date checks (a blank in a `notBlank()` typed column is the one error `"X" must have a value.`).
  - `required()`/`required(boolean)`/`aliases(...)` = the fluent form of `addColumn`'s `required`/`aliases` (header rule only).
    `notBlank()` = row rule, independent of `required`; a column that is both gets both.
  - Text: `maxLength(int)` / `maxLength(IntSupplier)` (code points, like a DB column; `Integer.MAX_VALUE` = no limit; a negative
    supplier result is `IllegalStateException`). Default on overflow = row error `"Job Title" is 45 characters long; at most 30 are
    allowed.` With `truncate()` the value is cut instead. The supplier is called ONCE per run, after the title line is accepted and
    before `checkHeader()`, only if the file has the column, never per row or per pass. DelimitedFileImport stays DB-free: a DB width
    is passed as a lambda (e.g. wrapping `Connection.getColumnWidth`, which throws `SQLException`).
  - Truncation happens in ONE place (`prepareRow`, before `checkRow`/`parseRow`): `getString(name)` returns the shortened text in
    check and parse alike (`df.getString` stays the file's text; `columnHasData` goes through `getString`). The cut is by code points
    (never splits a surrogate pair) and keeps trailing blanks it leaves. Each cut is a WARNING recorded once, in the check pass only
    (the parse pass recomputes silently): `Row 4: "Job Title" was 45 characters long and was shortened to 30 characters.` Warnings are in
    `Result.getWarnings()` / the summary after `run()`/`runChecked()` and in the new `public List<String> getWarnings()` on the instance
    (the only way to read them after `check()`, which returns just problems). A warning never makes a file unacceptable.
  - Numbers: `integer()` (fits int), `longInteger()`, `decimal()`; bounds (inclusive, declare the type first) `min/max/range` with
    `long`, `double` or `BigDecimal` (null = open). Parsing is lenient like a spreadsheet: `$`, commas, any white space ignored, optional
    leading sign, decimal point; no exponent/percent/text. Integer kinds ROUND a decimal half away from zero (`1500.5` -> 1501) before the
    range check; `decimal()` keeps the exact value (scale as written). Message: `"# Employees" must be a whole number from 0 to 1,000,000
    (found "50-100").` (also `of at least 0`, `of at most 9`; the type's own limit is named only when a value breaks it).
  - Dates: `date()` (= forms `DateUtils.parse` reads: `M/d/yyyy`, `M/d/yy`, `M.d.yyyy`, `M.d.yy`, `yyyy-M-d`), `date(fmt, more...)`,
    `dateTime(fmt, more...)`; bounds `min/max/range` with `LocalDate` (date) or `LocalDateTime` (date-time), inclusive. Formats are
    `DateTimeFormatter` patterns with fixed differences: `yyyy` = exactly 4 digits (this is how "03-15-24" is refused), `yy` = two-digit year
    with `DateUtils`' window (no more than 10 years ahead is 20yy else 19yy), `MM`/`dd` need 2 digits (`M`/`d` take 1 or 2), case-insensitive,
    STRICT resolution (Feb 30 and trailing text are errors, unlike `DateUtils.parse`), English month names/AM-PM. A format is checked at
    declaration (sample date formatted and re-parsed): a bad or unreadable pattern, or a date-time without a time, is
    `IllegalArgumentException`. Message: `"Start Date" must be a date such as 03/25/2024 (found "13/45/2024").` (the example is the
    format applied to 2024-03-25 14:30; several formats are joined with " or "); range: `must be a date from A to B` / `on or after A` /
    `on or before B` (`at or ...` for date-times).
  - Typed getters (protected; valid in `checkRow`/`parseRow`): `getInt` (integer), `getLong` (integer/longInteger), `getBigDecimal`,
    `getDouble` (any number), `getLocalDate`, `getIntDate` (YYYYMMDD) for date or date-time, `getLocalDateTime`, `getIntTime` (HHMM) for date-time.
    Blank / rule-broken / absent column give `0` (primitives) or `null` (BigDecimal, dates), so `checkRow` may call them freely; use
    `columnHasData` to tell blank from zero. An undeclared name is `IllegalArgumentException`; a type the column was not declared with is
    `IllegalStateException` (loud on purpose). The name is found like `getString` finds it (declared name any case/spacing, or the file's title).
  - Declaration mistakes (range before its type, range on text, a second type, `truncate()` with a type, backwards range, `NaN` bound, bad
    date format) throw from `initColumns()`: `check()` propagates, `run()`/`runChecked()` report "Unexpected error" in the result.
  - `addColumn(...)` returns `Column` (it returned `void` in older builds); source compatible, but callers compiled against the older Kiss must be recompiled.
- **Rules for the unrecognized columns: `protected Column unknownColumnRules()`.** One `Column` declaration for EVERY unknown column
  (those `getUnknownColumnIndexes()` lists), chained in `initColumns()` like any other: `unknownColumnRules().maxLength(() -> w).truncate()`.
  Internally the declaration is a template: after the title line is accepted each unknown column gets its own copy (own file title, own
  per-row value), so the rules run exactly as a declared column's: once per row in `check()`/`runChecked()`/the check pass of `run()`,
  before `checkRow`, errors in file order together with the declared columns', truncation as the same-worded warning recorded once (check
  pass only), the column named by the file's own title (shortened to 60 chars + "..." if longer). The run-time `maxLength(IntSupplier)` is read
  ONCE per run (not per column), only if the file has an unknown column. `required()`/`aliases()` on it throw `IllegalStateException`
  (they match a title to a declared name). A number/date type declared on it is enforced but there is no typed getter (read as text). The set
  of unknown columns is fixed when the title line is read: declare in `initColumns()`, a later declaration does not affect the run. Default
  (never called, or called with no rule): nothing changes. A subclass that keeps only some unknown columns applies its own selection; the
  rules cover all of them (a duplicate-title second column is unknown too and gets them).
  - `String getUnknownString(int fileColumnIndex)` / `getUnknownString(String title)`: the trimmed value with those rules applied (a truncated
    value is the shortened text, in `checkRow` and `parseRow` alike; `df.getString` stays the file's text). By index: any index not in
    `getUnknownColumnIndexes()` (declared column, empty title, out of range) is `IllegalArgumentException` (program error); by title: exact
    match on the file's text, first of equal titles wins, `""` if none.
- **Shortening a derived value: `protected String truncate(String label, String value, int max)`.** For a value the column rules cannot reach
  (e.g. a street cut out of a declared full-address cell). Cuts to `max` code points (never splits a surrogate pair, keeps trailing blanks the
  cut leaves, same as `Column.truncate()`), null -> null, `Integer.MAX_VALUE` = no limit, negative -> `IllegalArgumentException`. When it cuts it
  records `addWarning("\"label\" was X characters long and was shortened to N characters.")` (Kiss adds the quotes and the `Row n: ` prefix).
  De-duplication: the warning is recorded only while NOT in the parse pass (the `parsing` flag set by `readRows(true)`), so the same call made
  in `checkRow` and `parseRow` (or in one method both use) lists a cut once under `run()`, `runChecked()` and `check()`; within one row an
  identical warning (same label, value, limit) is also recorded once (`shortenedInRow`, cleared per row). Consequences: a value shortened ONLY in
  `parseRow` is never reported (shorten it in the check pass too); called from `checkHeader()` (or `deactivateMissing()`) it records a warning
  with no row prefix. The declared-column cut and this helper share `cutTo`/`shortenedMessage`, so the wording cannot drift.
- `Result`: `getErrors()`, `getWarnings()`, `isSuccess()`, counts, `getSummary()`.
- Transactions: the subclass owns them (commit in `commitBatch()`/`onFinish`, roll back in `onFailure`).

### OAuth 2.1 (`org.kissweb.oauth`)

Kiss implements all three OAuth 2.1 roles. Each is inert unless configured (no runtime cost, no files created). Full reference: `OAuth.md`.

- **Resource server** (`org.kissweb.oauth`) — validates *incoming* bearer tokens (JWTs) and publishes the RFC 9728 protected-resource discovery document. Enabled by setting `OAuthAuthorizationServer` in `application.ini`; every `MCPServerBase` subclass then requires a valid token automatically. Holds no persistent state (JWKS is cached in memory).
- **Authorization server** (`org.kissweb.oauth.as`) — *issues* tokens: authorization-code flow with mandatory PKCE (S256), token endpoint with refresh-token rotation + reuse detection, RFC 7591 dynamic client registration, RFC 8414 metadata, and JWKS. Enabled with `OAuthAsEnabled = true`. The app must register an `org.kissweb.oauth.as.UserAuthenticator` (in `KissInit.groovy`). Persists keys/clients/refresh-tokens to a private SQLite database (`oauth.db` by default; `OAuthAsSqliteFile`), separate from the application's main database; only SHA-256 hashes of refresh tokens are stored.  Optional: `SecondFactorProvider` (one-time code step), `OAuthRedirectUriAllowList` (approved redirect URIs, exact or `.../*`), `UserAuthenticator.authenticate(u, p, request)` for per-address limits, `OAuthSessionTtlSeconds = 0` (no session reuse).  Sign-in records and dynamic registrations are capped (`OAuthMaxPendingSignIns*`, `OAuthMaxRegisteredClients`, `OAuthUnusedClientTtlSeconds`); `ClientStore.remove` also revokes the client's tokens.  MCP bodies are limited by `MCPMaxRequestBytes`.  `Connection.executeImmediate` leaves the connection in auto-commit mode if the statement throws, so every later `commit()` fails; do not run a statement that may fail (`VACUUM`) on a shared connection.  `./bld jar` compiles into its own `work/jar-classes`; after `./bld unit-tests` that directory and `Kiss.jar` hold the tests, so build the jar last.  Kiss's `SecurityHeadersFilter` (`Referrer-Policy: no-referrer`, CSP `form-action 'self'`) breaks a form that posts through the `CorsFilter` or redirects to another origin; the AS pages override both headers, and any new server-rendered form page must do the same.
- **Client / relying party** (`org.kissweb.oauth.client`) — *obtains* tokens from a *remote* OAuth 2.1 server and presents them on outbound calls. Drives the authorization-code + PKCE flow with automatic discovery (RFC 9728 → RFC 8414 / OIDC) and DCR when no `ClientId` is configured; captures the redirect at the built-in `/oauth/client/callback` servlet; refreshes access tokens automatically (single-flight per provider, honoring rotation). Supports **multiple providers**, each declared in its own `application.ini` section:

  ```ini
  [OAuthClient myprovider]
  Url          = https://remote.example.com/mcp   ; required
  Scopes       = mcp:read mcp:write               ; optional
  ClientId     =                                  ; blank => Dynamic Client Registration
  ClientSecret =                                  ; only if pre-registered + confidential
  ```

  Usage:
  ```java
  import org.kissweb.oauth.client.OAuthClient
  OAuthClient client = OAuthClient.forProvider("myprovider")
  if (!client.isAuthorized())
      redirectBrowserTo(client.beginAuthorization("http://localhost:8001"))
  String token = client.getAccessToken()   // refreshes as needed (discovery/registration happen in beginAuthorization)
  ```
  `getAccessToken()` throws `OAuthAuthorizationRequiredException` when an interactive login is needed.

**Shared database:** the client persists its cached discovery, registration, and tokens in the **same** `oauth.db` the authorization server uses (reusing `OAuthSqliteStore`'s connection and lock) — there is no separate client database. All `oauth.db` access (AS and client) goes through the Kiss `org.kissweb.database` API, never raw JDBC.

### Client-Side State Persistence (`AppState`)

`src/main/frontend/kiss/AppState.js` is the framework's single client-side state store. It holds arbitrary front-end state that must survive page navigation and reload; the session token is not special — it is the reserved entry `_uuid` stored alongside everything else. It is the **only** module permitted to access `window.localStorage` / `window.sessionStorage` directly (the same layering rule DOMUtils applies to the DOM).

The backing store is chosen once at startup from `SystemInfo.stateStore` (in `src/main/frontend/SystemInfo.js`):

| Value | Backing store | Behavior |
|---|---|---|
| `'session'` (default) | sessionStorage | survives reload; **per-tab** (each tab is its own isolated session, so two tabs never clobber each other's state); cleared on tab close |
| `'local'` | localStorage | survives reload, new tabs, and Electron restarts; **shared** across tabs of the origin |
| `'memory'` | in-memory only | classic single-page behavior; lost on reload |

Per-tab (`'session'`) is the default. Consequence: a new browser tab starts with no token and so requires its own login — the session does **not** carry across tabs (reload within a tab still resumes). If Web Storage is unavailable (private mode, disabled, quota), `AppState` falls back to in-memory so the app still runs. Keys are namespaced (`kiss.`) so `clear()` removes only Kiss state. Values are JSON-serialized (no `Date`/`Map`/functions survive). (There is no cross-tab logout coordination — under the per-tab default it's unnecessary.)

API (all static): `init()`, `set(key, value)` (`undefined` removes), `get(key)`, `has(key)`, `remove(key)`, `keys()`, `clear()`, `backend()`.

**Cross-screen app data** — `Utils.saveData(key, val)` / `getData(key)` / `getAndEraseData(key)` are backed by `AppState` (under a `data.` sub-namespace, so they can't collide with `_uuid`/`_bootId`). Data passed between screens therefore survives reload and is per-tab, which matters because a router-driven reload would wipe anything held only in memory.

`Server.js` consumes it: `Server.setUUID()` writes `_uuid` through `AppState`, the `Server.uuid` getter reads it, and `Server.logout()` calls `AppState.clear()`. The bootstrap (`src/main/frontend/kiss/bootstrap.js`) loads `AppState.js` and calls `AppState.init()` before `Server.js`.

`AppState` exposes the persisted `_uuid`; the [Router](#client-side-routing-router) uses it for session resume.

### Client-Side Routing (`Router`)

`src/main/frontend/kiss/Router.js` is a hash-based client-side router that gives each screen its own URL. Hash routing (`#/controls`, `#/customer/123`) needs no server-side URL rewriting, so it works identically on the dev static server, `file://`, Electron, and a deployed WAR. The hash changes per screen (deep-linkable, bookmarkable) and the browser Back/Forward buttons become in-app navigation.

It maps the hash onto Kiss's two navigation levels: **full-body screens** (a shell or login, loaded by replacing `document.body`) and **sub-screens** (loaded into a shell region such as `app-screen-area`). Routes are registered in the application-owned **`src/main/frontend/routes.js`** via `Router.add(path, def)`; `index.js` calls `Router.start()` once components are loaded.

Route definition fields: `page` (loadPage path, or a function returning one — used for device-aware mobile/desktop selection), `tag` (container id; omit for full-body — defaults to the home shell's region when fallback routing is on), `shell` (the route hosting a sub-screen; **defaults to the default route**, so it's usually omitted), `focus`, and `auth` (default `true`; set `false` for public routes like login). Path params (`:id`) are parsed, passed to the screen via `loadPage`'s `argv`, and readable with `Router.params()`, so a deep-linked screen can rebuild its state from the URL. A `?tag=` on the URL (or `Router.go(path, tag)`) overrides a screen's region at navigation time.

**File-based fallback** (`Router.setScreenRoot(root, {shell, tag})`): with it enabled, a URL matching no registered route is loaded as a screen *path* under `root` — e.g. root `'screens'` makes `#/Reports/Daily` load `screens/Reports/Daily` into the configured shell/tag, no `Router.add` needed. Register routes only for screens needing a clean/stable URL, params, or special metadata; the rest resolve by convention. Fallback screens always require auth; `..`/empty segments are rejected (no traversal out of the root); and note this makes every screen file under the root URL-addressable (the route table is no longer an allowlist).

API (all static): `add`, `setDefault`, `setScreenRoot`, `start`, `isStarted`, `go(path, tag?)` (push history), `replace(path)` (no Back step), `params()`, `query()`, `returnTarget()`, `current()`.

Dispatch (on `start` and every `hashchange`): match the route → if `auth !== false` and `AppState.get('_uuid')` is absent, `replace('/login?return=<hash>')` → otherwise ensure the shell occupies the body (if any), then `loadPage` the screen. **Session resume** falls out of this: a deep link with a persisted `_uuid` loads straight through, validated lazily by the first `/rest` call (a stale session returns `_ErrorCode 2` → `Server.logout()` → login with a return-URL).

Login/logout integration: `login.js` calls `Router.replace(Router.query().return || '/')` on success (so Back doesn't return to login); `Server.logout()` performs a full page reload of a fresh `index.html`, landing on the login route via `Router.loginHash(captureReturn)` — the single place the login route's URL form (`#/login`, `#/login?return=...`) is defined, also used by `Router.gotoLogin` (see the boot-id section: the reload is what lets an open tab pick up a new release). The login screens install no back-button blocker: Back navigates between screens, which is the intended behavior under routing. `DOMUtils.preventNavigation` is an opt-in per-screen unsaved-changes guard and should not be applied globally.

### Browser Security: CSP and Security Headers

The entire Content-Security-Policy is delivered as an **HTTP response header** by `SecurityHeadersFilter` (`src/main/core/org/kissweb/restServer/SecurityHeadersFilter.java`). It self-registers via a `@WebFilter("/*")` annotation (no `web.xml` entry, the same way `MCPServerBase` servlets use `@WebServlet`), so it ships entirely inside the application WAR and needs no servlet-container configuration. CSP is **not** delivered via a `<meta>` tag: the `Content-Security-Policy-Report-Only` form used during rollout is invalid in a meta tag (browsers ignore it), and a header is the single source of truth for the production/Electron deployments (all served by Tomcat).

- The XSS-relevant policy is the constant `SecurityHeadersFilter.CONTENT_SECURITY_POLICY` (`script-src 'self'`, `object-src 'none'`, `style-src 'self' 'unsafe-inline'` for CKEditor/AG-Grid, `img-src 'self' data: blob:` for `binaryCall` images, `connect-src 'self'` — pages this filter covers are always served by the back end itself, etc.). A separated production back-end must be added to `connect-src`.
- Per-deployment overrides in `application.ini` (`[main]`): `SecurityHeaders = false` disables the filter entirely (for applications whose front end predates the bootstrap kernel whose hash the CSP pins), and `CspReportOnly = true` switches to report-only. Defaults (absent keys) are enabled + enforcing.
- It **ships enforcing**: the filter's `CSP_REPORT_ONLY` flag is `false`, sending the XSS policy as `Content-Security-Policy` (violations are blocked, not merely logged). To re-validate after a policy change, set `CSP_REPORT_ONLY = true` to return to `Content-Security-Policy-Report-Only` (violations logged, nothing blocked), exercise every screen until the console is clean, then flip back. **Validate by browsing the app via the Tomcat origin (the back-end port, `http://localhost:8001` with the default port block)** — the dev static server (a prebuilt `SimpleWebServer.jar`) cannot set headers, and `file://` has no server, so those contexts receive no CSP.
- The filter always also sends the header-only protections: `Content-Security-Policy: frame-ancestors 'none'` + `X-Frame-Options: DENY` (clickjacking, enforced regardless of rollout phase), `X-Content-Type-Options: nosniff`, `Referrer-Policy: no-referrer`, and `Strict-Transport-Security` (only when `request.isSecure()`).

The CSP allows **one** inline script: the byte-stable bootstrap kernel in `index.html`, pinned by a `'sha256-…'` in `script-src` (everything else is external, served under `'self'`). Inline `<style>` is allowed via `style-src 'unsafe-inline'`. The kernel carries no per-deployment values, so its hash is stable; if it is ever edited, recompute the hash and update `SecurityHeadersFilter`.

**No inline event handlers and no inline scripts in any page or component.** The enforcing CSP has no `'unsafe-inline'` or `'unsafe-hashes'` for scripts, so `oninput=`, `onclick=`, `onsubmit=`, `onload=` attributes and `<script>` bodies are silently blocked wherever the back end serves the page (the dev static server sends no CSP, so the failure hides during front-end development). Components copy unknown attributes onto the inner `<input>`, so `<text-input oninput="...">` looks right and never runs. Attach handlers in JS: the component methods (`onclick`, `onChange`, `oninput`, `onEnter`) in screens; a native `el.addEventListener` inside components; `form.addEventListener('submit', e => e.preventDefault())` to stop a form submitting. A component that must run its own `input` handler (a keystroke mask) uses native `addEventListener` registered before any `DOMUtils.on(el, 'input', ...)`, because `DOMUtils.on` keeps one tracked handler per element per event type and would replace it; registering first also lets `onCChange` functions see the cleaned value. Standalone pages (e.g. `DeviceInformation.html`) load a sibling `.js` with `<script src>` and start from `DOMContentLoaded`.

### Cache Busting (force-refresh every file on upgrade)

Kiss refreshes **all** downloaded files on a new release from a single version number, with no server configuration (works on the dev static server, `file://`, Tomcat, and Electron). It solves the chicken-and-egg problem — the version that drives busting can't itself be served stale — by keeping the version in the only perpetually-fresh file, `index.html`.

- **Version + mode** live in `index.html`: `<meta name="app-version">` (the version of the **application**, not of the Kiss framework) and `<meta name="app-mode">` (`development` or `production`; any other value behaves as development). In `production` mode the bust token is `app-version` (stable across a release, so the browser caches everything until the version changes). In `development` mode the kernel instead uses a fresh **per-page-load timestamp** as the token, so dev caches nothing and a plain reload always re-fetches every file. The `?now` freshness redirect for `index.html` itself runs in **both** modes. These are the only per-deploy cache values. The source ships with `EDIT-1` / `development`.
- **`./bld war` auto-stamps production values** (`Tasks.stampVersion()`): it sets `app-version` to a fresh UUID, `app-mode` to `production`, and `SystemInfo.releaseDate` to the build date — but only in the WAR's staged copies (`work/exploded`), so the source keeps its `EDIT` placeholders. It edits only the meta values, never the kernel, so the CSP hash is unaffected. Every WAR therefore force-refreshes all clients with no manual version bump. **After the WAR is jarred, `war()` restores the staged `index.html` and `SystemInfo.js` from source** (`copyForce`, as it does for the `web-secure.xml`→jar→`web-unsafe.xml` swap), so `work/exploded` never holds production busting: `develop`/`start-backend` copy mtime-incrementally and would not overwrite the newer stamped files, silently running dev with a fixed `?ver` pinning stale code plus the `?now` double load.
- A **byte-stable inline kernel** in `index.html` keeps `index.html` itself uncached via the `?now` redirect, reads the version from the meta, exposes **`window.cacheBust(url)`** (appends `?ver=<version>`), and loads `kiss/bootstrap.js` busted.
- **`bootstrap.js`** loads everything else through `bust()`: stylesheets, third-party libs (AG-Grid/CKEditor), `SystemInfo.js`, and all framework + application JS. `getScript`/`getScripts` and `Utils.getHTML` (screens) are busted; `Utils.bustHtmlResources` rewrites relative `<img src>` in loaded HTML *before* insertion (so the un-busted URL is never fetched).
- **Why it's rock-solid:** the version sits in always-fresh `index.html` and the kernel is byte-stable, so a stale cached `index.html` self-heals — its identical kernel redirects to a fresh copy and re-reads the fresh version. No cacheable file in the chain can pin a stale version.
- `bootstrap.js` mirrors the meta values onto `SystemInfo.softwareVersion` / `SystemInfo.controlCache` after loading `SystemInfo.js`, so existing references keep working.
- **`DOMUtils.fetchHTML`** (a generic `$.get` replacement) participates too: a relative URL is fetched with the standard bust token, conservatively — pre-existing query arguments are preserved (the token is appended), a `#fragment` stays in place, and URLs that are absolute (`http:`, `https:`, `//`), `data:`, `blob:`, or that already carry a `ver=` argument are left untouched. In development it also fetches with `no-store` (mirroring `Utils.getHTML`); on a page not booted through the kernel its behavior is unchanged.
- **Not covered:** `background-image:url()` inside CSS (the browser resolves those static URLs) — those refresh when their stylesheet is re-fetched, so rename a CSS-referenced asset when changing it in place. Note that version-busting is global, so every release re-downloads even unchanged third-party libs.

## Model Context Protocol (MCP)

MCP is the open protocol AI assistants use to talk to external tools and data. Kiss provides app-neutral base classes for both sides of the protocol — exposing tools to an AI assistant (server) and consuming a remote MCP server's tools (client). Both speak JSON-RPC 2.0 over HTTP (`PROTOCOL_VERSION = "2025-06-18"`), interoperate directly with each other, and share the same JSON-RPC error-code constants. Each side intentionally leaves the same features unimplemented (resources, prompts, sampling, server-initiated requests, SSE/`text/event-stream` streaming, and `Mcp-Session-Id` session management) — each can be added incrementally.

### Server (`org.kissweb.MCPServerBase`)

Base class for **serving** an MCP endpoint. Handles the JSON-RPC envelope, the `initialize` handshake, `ping`, notifications, and dispatch to `tools/list` / `tools/call`. Extends `RestServerBase`, so a subclass is registered with a `@WebServlet` annotation (no `web.xml`) and **must reside under `src/main/precompiled/`** (discovered by annotation scanning at startup; no hot reload — run `./bld -v build` and restart after edits).

Required hooks: `getServerName()`, `getServerVersion()`, `listTools()` (the tool catalog), `callTool(String, JSONObject)` (execute a tool). Optional hooks: `authenticate(...)` (default: validate an OAuth 2.1 bearer token when `OAuthAuthorizationServer` is configured, otherwise allow all), `getCapabilities()`, `dispatchExtension(...)`. Static helpers: `textBlock`, `toolResult`, `toolError`, `buildSchema`.

Tool-specific failures should be returned with `toolError(...)` (`isError: true`) — which the model sees and can react to — rather than thrown (a thrown exception becomes a JSON-RPC internal error the model does not see). Template: `com.mycompany.MCPServerExample` (`urlPatterns="/mcp-example"`).

### Client (`org.kissweb.MCPClientBase`)

Base class for **consuming** a remote MCP server — the mirror image of `MCPServerBase`. Handles the client side of the same wire protocol: the `initialize` handshake plus `notifications/initialized`, `ping`, and `tools/list` / `tools/call` requests, over HTTP via `RestClient`. Unlike the server, it is core framework code under `src/main/core/` and is used by **instantiating or subclassing it from a backend service** — there is no servlet registration.

The `initialize` handshake runs **lazily** on the first request, so callers can go straight to `listTools()` / `callTool(...)` (or call `initialize()` explicitly to inspect the server's capabilities first).

| Member | Description |
|---|---|
| `getServerUrl()` | **Required** hook — full URL of the remote MCP endpoint (per Kiss convention, read from `application.ini`) |
| `getClientName()` / `getClientVersion()` | Optional — `clientInfo` sent during initialize (defaults provided) |
| `getOAuthProviderName()` | Optional — name of an `[OAuthClient <name>]` provider to obtain bearer tokens from (default: none) |
| `applyAuthentication(JSONObject headers)` | Optional — attach auth headers per request (default: OAuth bearer when a provider is set; override for basic auth, a static API token, etc.) |
| `getClientCapabilities()` | Optional — client capabilities sent during initialize (default: none) |
| `setTimeouts(connect, request)` | Connect / request timeouts (defaults 30 s / 60 s) |
| `initialize()` | Run (once) the handshake; returns the server's `initialize` result |
| `listTools()` | Fetch the tool catalog as a `JSONArray` (auto-follows `nextCursor` pagination) |
| `callTool(name, args)` | Call a tool; returns the raw result object (inspect with `isError` / `textOf`) |
| `callToolText(name, args)` | Call a tool and return its concatenated text; throws `MCPClientException` if `isError` |
| `ping()` | Liveness check |
| `call(method, params)` / `notify(method, params)` | Generic JSON-RPC request / notification for methods without a wrapper |
| `getServerInfo()` / `getServerCapabilities()` / `getNegotiatedProtocolVersion()` | Populated by the handshake |
| `isError(result)` / `textOf(result)` (static) | Read a `tools/call` result — error flag, and `text` content blocks joined with newlines |

**Authentication is the symmetric counterpart of the server's:** the server *validates* incoming bearer tokens (resource-server role); the client *obtains* them via the existing `OAuthClient` (relying-party role). Set `getOAuthProviderName()` to a configured provider and every request carries a transparently-refreshed `Authorization: Bearer …`. When an interactive login is required, `OAuthAuthorizationRequiredException` propagates out of the call — kick off `OAuthClient.beginAuthorization(...)` rather than treat it as an error.

Failures throw `MCPClientBase.MCPClientException` (a `RuntimeException`) — JSON-RPC errors from the server, non-2xx HTTP, unparseable bodies, or transport failures; `getCode()` carries the JSON-RPC error code when present (else `0`). A *tool* failure the model is meant to see arrives instead as `isError: true` in the result, not as this exception.

Template: `com.mycompany.MCPClientExample`.

```java
import org.kissweb.MCPClientBase
import org.kissweb.restServer.MainServlet

class MyMcpClient extends MCPClientBase {
    protected String getServerUrl()         { return MainServlet.getEnvironment("RemoteMcpUrl") }
    protected String getOAuthProviderName() { return "myprovider" }   // optional
}

MyMcpClient client = new MyMcpClient()
JSONArray tools = client.listTools()                                  // runs initialize on first call
String reply = client.callToolText("echo", new JSONObject().put("message", "hi"))
```

## Database Features

- **Record API**: Simplified database operations
  - `newRecord()` - Create new record
  - `fetchOne()` - Get single record
  - `fetchAll()` - Get multiple records
  - `fetchAllJSON()` - Get multiple records as JSON array
  - `addRecord()` - Insert new record
  - `update()` - Update existing record
  - `delete()` - Delete record
- **Connection Methods**:
  - `execute(String sql, Object... args)` - Execute parameterized SQL statements (INSERT, UPDATE, DELETE)
  - `exists(String sql, Object... args)` - Check if records exist. Implemented as `fetchOne(sql, args) != null` so it routes through the framework's per-vendor `limit()` and works uniformly across all five supported databases. Pass a plain WHERE-clause query (do not pre-wrap with `SELECT EXISTS(...)` or pre-add `LIMIT`)
  - `fetchCount(String sql, Object... args)` - Count rows that would be returned by the given select. Wraps the query as `SELECT COUNT(*) AS n FROM (...) tmp123`; the explicit `AS n` alias and bare table alias are portable across PostgreSQL, MySQL, SQLite, SQL Server, and Oracle
  - `fetchAllJSON(String sql, Object... args)` - Fetch results directly as JSON array
  - `getColumnWidth(String table, String column)` - the declared width in characters of a column of the current schema,
    for checking a value before writing it. Cached JVM-wide per `metadataScopeKey()` + table + column (thread-safe,
    case-insensitive names, exact match: `_` is a character, not the `DatabaseMetaData` pattern wildcard). A text/unbounded
    column, a column reporting no positive size, and a MISSING column/table all answer `Connection.UNLIMITED_COLUMN_WIDTH`
    (`Integer.MAX_VALUE`) and never throw for that reason; a missing column is not cached (a patch may add it later). An
    `SQLException` from the metadata read propagates (an outage must not silently switch a check off). `getColumnSize` is the
    older uncached, pattern-matching call that answers -1 for a missing column.
- **Field Access Methods**:
  - `getString()` - Get string value
  - `getInt()` - Get integer value
  - `getDateTime()` - Get timestamp/datetime value
    - **Important**: Returns `java.util.Date` object, NOT `Timestamp`
    - This is a common misconception that can lead to incorrect type casting
    - Always use: `Date date = record.getDateTime("column_name")`
    - Never cast to `Timestamp` or assume `Timestamp` type
  - `setDateTime()` - Set timestamp/datetime value
  - Similar getters/setters for all data types
- **Connection Management**: Automatic connection pooling via C3P0
- **Multi-Database Support**: Write once, run on any supported database
- **Transaction Support**: Built-in transaction management
- **Schema Support**: Can specify schema in table names (e.g., "admin.users")

### Schema Survives Rollback (PostgreSQL search_path is transactional)

In PostgreSQL, `SET search_path` (what JDBC `setSchema` executes) issued inside a transaction is
undone if that transaction rolls back, so the next transaction would silently run in the wrong
schema (typically `public`) and fail with "relation ... does not exist". `Connection.setSchema()`
therefore remembers the schema, and `Connection.rollback()` re-asserts it on the JDBC connection
right after the rollback. Re-assertion is PostgreSQL-only (other databases' schema/catalog switch is
not transactional); failures are logged at error level and rethrown. `Connection.reassertSchema()` is
public: any code that rolls back the same physical JDBC connection by other means (e.g. an ORM sharing
the connection) must call it on the Kiss `Connection` that set the schema, immediately after its rollback.
The remembered schema is per Kiss `Connection` object, so it must be the same object that called `setSchema`.

### Primary Key Discovery Across Schemas/Catalogs

`Connection.getPrimaryColumns(table)` and `Connection.getPrimaryColumnName(table)` resolve a
table's primary key via JDBC's `DatabaseMetaData.getPrimaryKeys(catalog, schema, table)`. When
the same table name exists in more than one schema or catalog on the connected database (for
example, an application that gives every tenant its own schema, or one that also has a
shared/admin schema), that JDBC call, if not narrowed, returns one row per schema/catalog the
table exists in -- so a single-column key comes back duplicated once per schema, which is
indistinguishable from a genuine multi-column composite key unless something accounts for it.

Both methods narrow the lookup to the connection's own current schema/catalog when the driver
reports one (PostgreSQL via `getSchema()`, which reflects the first entry of `search_path`;
MySQL, which has no independent schema concept, via `getCatalog()`; other database types try
both), falling back to the original unnarrowed call when the driver returns null or throws
(`getSchema()` is JDBC 4.1+ and some drivers don't implement it), or when the narrowed call
comes back empty. As a second, always-applied guard -- independent of whether the narrowing
above worked -- the raw metadata rows are de-duplicated by schema: rows matching the
connection's current schema are kept; if none match, the rows of whichever schema appeared
first are kept. A genuinely composite key (several *different* columns within one schema) is
unaffected by either guard: those rows share a single schema, so all of them survive, in
`KEY_SEQ` order.

A name that states its schema (`schema.table`, `catalog.schema.table`; `database.table` on MySQL) is
looked up in that schema only, with no fallback, so `db.newRecord("admin.tenant")` can be updated and deleted.

**Single source of truth -- `Command.getPriColumns(Cursor)` delegates to
`Connection.getPrimaryColumns(table)`.** `Record.update()`/`Record.delete()` need a table's
primary-key columns twice for the same operation: once to build the WHERE-clause SQL *text*
(always via `Connection.getPrimaryColumns(table)`), and, when the `Record` was read in via a
SELECT cursor rather than freshly constructed, again to supply the WHERE-clause parameter
*values* to bind, via `Command.getPriColumns(Cursor)`. These two calls **must always agree** on
how many columns make up the key -- otherwise the number of `?` placeholders in the generated
SQL and the number of values bound to it diverge, and the JDBC driver throws a
"column index out of range" error on every `update()`/`delete()` of a fetched row. For that
reason `Command.getPriColumns(Cursor)` contains no primary-key resolution logic of its own; it
purely delegates to `Connection.getPrimaryColumns(c.getTableName())`, so there is exactly one
place in the framework that decides a table's primary-key columns. Do not reintroduce a separate
`DatabaseMetaData.getPrimaryKeys(...)` call or cache inside `Command`; duplication there makes the counts diverge.

**Caching assumption.** Both methods cache their result per table name only, not per
schema/catalog. This is safe under the assumption that one `Connection` instance is bound to a
single schema/catalog for its entire life (e.g. a fixed JDBC connection string, or a
multi-tenant application that sets the current schema once per request before any application
code runs) and is never repointed at a different schema mid-life after primary-key metadata for
some table may already have been cached. An application that does change a connection's current
schema after use is responsible for its own cache invalidation (or for using a fresh
`Connection` per schema) -- Kiss does not detect that case.

## Business Rules (org.kissweb.rules)

Optional. Rules are run by the Morendo rule engine (CLIPS language). They need
`morendo-core-<version>.jar` in the application's `libs/` and Java 21 or later; without the jar Kiss
builds and runs exactly as before, because `MorendoEngine` (package-private) is the only class that
names Morendo and reaches it by reflection. Full explanation with a worked example: the book,
chapter "Business Rules" (`book/chapters/ch32-rules.tex`).

- **Base, loaded once.** `KissInit.groovy`: `RuleSession.load("sales-rules", "rules/common.clp",
  "rules/sales.clp")`. The first argument is a label services open the base by; the files (relative
  to `src/main/backend`, or absolute) are read in order into one base. Several `load` lines make
  several bases. A mistake in a file, a missing file and a missing jar are reported there, at
  start-up. A change to a base file needs a restart.
- **Rule files need no `deftemplate`.** The slots of each fact name are worked out from the rules.
  Base facts go in `deffacts`; a file that asserts facts itself or calls `(reset)` is refused.
  Comments are `;;`. Write a `deftemplate` only for a multislot, a type or a default.
- **Session, one per request.** `RuleSession rules = RuleSession.open(db, "sales-rules")`, or
  `RuleSession.open("sales-rules")` with no database. No `try`, no `close`: Kiss closes it when the
  service or cron job ends.
- **Facts.** `rules.add(db.fetchAll(...))` / `rules.add(db.fetchOne(...))` make each row a fact named
  after its table (the table of the query's first column, so give a join a name:
  `rules.add("order_line", rows)`), and return what they were given. `rules.add("request", [type:
  "rush"])` adds a fact from a map. A column no rule uses is ignored; a column the rules use that
  the row lacks is an error; in a map every key must be a slot the rules use. A name no rule uses is
  ignored with a warning. null is nil; `java.sql.Date`/`LocalDate` become int YYYYMMDD and
  `java.sql.Time`/`LocalTime` int HHMM; a `Timestamp` becomes an `Instant`; binary data is an error.
- **Conclusions.** `rules.getFacts("hold")` runs the waiting rules and returns the facts of that
  name as a `List<Map>`. Adding a fact runs no rule. `rules.fire()` runs them without asking for
  facts. Rules do not write to the database; the service does.
- **Kept in step.** For a session opened with `db`: `rec.update()` on an added record changes its
  fact, `rec.delete()` removes it, `db.rollback()` puts the session back to the base facts (add the
  rows again). A row changed any other way leaves its fact as it was.
- **A service's own rules.** `rules.addRuleFile("rules/rush.clp")` or `rules.addRules(text)`, before
  the session's first fact. They apply to that session only, and a changed file takes effect at the
  next request, with no restart.
- **Errors** are `RuleException` (unchecked). What a rule prints with `(printout t ...)` goes to
  standard output (catalina.out).
- **Tests:** `src/test/core/org/kissweb/rules/`. They skip themselves without the jar in `libs/`
  (`unit-tests` bundles it when present). `RuleSessionPostgresTest` needs `-Dkiss.test.postgres=true`.
- To remove the jar from an application: delete it from `libs/` and run `./bld clean` (a copy stays
  in `work/exploded/WEB-INF/lib` otherwise).

Two generic hooks were added for this and know nothing about rules:

- `org.kissweb.database.ConnectionListener` (`Connection.addListener`/`removeListener`):
  `recordUpdated(rec, changedColumns)`, `recordDeleted(rec)`, `rolledBack(conn)`, called after the
  database operation. With no listener each call site is one null check.
- `org.kissweb.RequestCleanup`: `add(AutoCloseable)` registers something to be closed when the
  current request ends. `ProcessServlet.closeSession()` runs it before closing the connection (a
  streaming service's list is closed when its stream ends), and `Cron` after each job.

## Database Record Insertion Pattern

Rather than using SQL INSERT commands to insert records, always use the Kiss pattern:

```java
Connection db = ...;
Record rec = db.newRecord("table_name");
rec.set("column1", val1);
rec.set("column2", val2);
...
rec.addRecord();
```

This pattern provides a cleaner, more maintainable approach to database record insertion compared to raw SQL INSERT statements.

## SQL Query Generator

The Kiss framework includes an automatic SQL query generator that determines join paths from the database schema. Given a set of tables referenced in SELECT, WHERE, ORDER BY, etc., it finds the shortest join path using BFS on foreign key relationships and produces the correct SQL.

### Architecture

Three classes in `org.kissweb.database`:

- **SchemaGraph** — models tables as nodes and FK relationships as edges; finds join paths via BFS
- **QueryBuilder** — fluent API to specify select/where/order and produce SQL
- **SchemaGraph.Edge** — represents a single or composite foreign key relationship

File locations:
```
src/main/core/org/kissweb/database/SchemaGraph.java
src/main/core/org/kissweb/database/QueryBuilder.java
src/test/core/org/kissweb/database/QueryBuilderTest.java
```

### Quick Start

```java
// Build the schema graph (once at startup)
SchemaGraph graph = SchemaGraph.fromDatabase(connection);

// Optionally cache it to a file
graph.saveToFile("schema-cache.txt");

// On subsequent startups, load from cache instead
SchemaGraph graph = SchemaGraph.loadFromFile("schema-cache.txt");
```

```java
// Build and execute a query via Connection
List<Record> records = conn.newQueryBuilder()
    .select("employee.first_name", "employee.last_name")
    .select("department.name AS dept_name")
    .select("building.address")
    .where("project.project_id = ?", projectId)
    .where("employee.active = 'Y'")
    .orderBy("employee.last_name")
    .orderBy("employee.first_name")
    .fetchAll();

// Returns Kiss Record objects — use existing Record API
for (Record r : records) {
    String name = r.getString("first_name");
    String dept = r.getString("dept_name");
}
```

The system automatically generates:
```sql
SELECT employee.first_name, employee.last_name, department.name AS dept_name, building.address
FROM project
JOIN project_assignment ON project_assignment.project_id = project.project_id
JOIN employee ON project_assignment.employee_id = employee.employee_id
JOIN department ON employee.department_id = department.department_id
JOIN building ON department.building_id = building.building_id
WHERE project.project_id = ?
  AND employee.active = 'Y'
ORDER BY employee.last_name, employee.first_name
```

### SchemaGraph

`SchemaGraph` models a database schema as a graph where tables are nodes and foreign key relationships are edges. Given a set of tables, it finds the shortest join path connecting them using BFS. All table and column names are case-insensitive (stored lowercase internally). After construction, a `SchemaGraph` is thread-safe for concurrent read operations.

**Construction:**

| Method | Description |
|---|---|
| `new SchemaGraph()` | Create empty graph for programmatic population |
| `SchemaGraph.fromDatabase(Connection conn)` | Build graph from JDBC metadata (reads all tables and FKs) |
| `SchemaGraph.fromDatabase(Connection conn, String schema)` | Build or retrieve cached graph for schema (thread-safe) |
| `SchemaGraph.loadFromFile(String path)` | Load graph from a cache file |

**Populating:**

| Method | Description |
|---|---|
| `addTable(String tableName)` | Declare a table (optional — auto-created by `addForeignKey`) |
| `addForeignKey(String fromTable, String fromColumn, String toTable, String toColumn)` | Declare a single-column FK |
| `addForeignKey(String fromTable, String[] fromColumns, String toTable, String[] toColumns)` | Declare a composite (multi-column) FK |

**Querying:**

| Method | Description |
|---|---|
| `hasTable(String tableName)` | Check if a table exists in the graph |
| `getTables()` | Return all table names (`Set<String>`) |
| `getEdges(String tableName)` | Return all FK edges incident on a table |
| `findJoinPath(Set<String> tables, String rootTable)` | Find shortest join path connecting all tables via BFS |

**Caching:**

| Method | Description |
|---|---|
| `saveToFile(String path)` | Write graph to a text file |
| `loadFromFile(String path)` | Read graph from a text file |
| `clearSchemaCache()` | Clear entire in-memory schema cache |
| `clearSchemaCache(String schema)` | Remove one entry from in-memory schema cache |

Cache file format:
```
# SchemaGraph cache v1
TABLE employee
TABLE department
FK employee department_id department department_id
FK order_line order_id,product_id order_product order_id,product_id
```

**Schema Loading Strategies:**

1. **Automatic from JDBC metadata (recommended):** `SchemaGraph.fromDatabase(connection)` — Uses `DatabaseMetaData.getImportedKeys()` for each table. Works on all five supported databases.
2. **Programmatic declaration:** Create `new SchemaGraph()` and call `addForeignKey()` manually.
3. **Hybrid:** Load from database then add additional FKs programmatically.
4. **Cached:** `SchemaGraph.loadFromFile("schema-cache.txt")`

**Edge:** `SchemaGraph.Edge` represents a foreign key relationship (single or composite). Methods: `getFromTable()`, `getToTable()`, `getFromColumn()`, `getToColumn()`, `getFromColumns()`, `getToColumns()`, `isComposite()`, `buildOnCondition(fromAlias, toAlias)`.

### SortBuilder (server-side sort key -> ORDER BY)
`org.kissweb.database.SortBuilder` maps client-sent sort keys to fixed SQL so client text never reaches SQL. Client side: see "AGGrid Server-Side Sorting" (`setServerSort` / `setSortIndicators`).
- Register once (static init): `new SortBuilder().key("rep", text("p.lname"), text("p.fname")).key("status", raw("st.seqno")).join(JOIN_SQL, "lastMail")`. Helpers: `text(col)` (case-insensitive, empty/whitespace = blank), `zeroBlank(col)` (0 = blank), `raw(sql)` (verbatim, must yield NULL when blank); an `Expr` lambda `t -> ...` receives the `ConnectionType` (use `textSql(t, col)` inside it).
- Per request: `build(db.getDBType(), List<Sort.of(key, asc)>, Sort.of(defaultKey, true), tiebreakItems...)` returns `Result`: `orderBy()` ("order by ..." with no surrounding spaces, empty if nothing), `joins()` (each needed join once, trailing space) / `joinList()`, `rejectedKeys()` (unknown non-blank keys, trimmed, deduped; client text - sanitize before logging). Blank keys are silently ignored; unknown keys are never an exception. The default is used only when no key was usable; tiebreak items (verbatim, include their own direction) go last. A default that is not registered, or a join naming an unregistered key, throws IllegalArgumentException (programmer error).
- Every expression gets the direction; blanks sort LAST in both directions. PostgreSQL/Oracle/SQLite emit `x asc nulls last`; MySQL/SQL Server emit `case when x is null then 1 else 0 end, x asc`. Text blank rule: PG `lower(nullif(btrim(x), ''))`, SQL Server `lower(nullif(ltrim(rtrim(x)), ''))`, Oracle `lower(trim(x))`, MySQL/SQLite `lower(nullif(trim(x), ''))`. Raw expressions, joins and tiebreaks are not translated.

### QueryBuilder

**Construction:**

- **From Connection (recommended):** `conn.newQueryBuilder()` — creates a QueryBuilder using the connection's schema graph
- **From Command:** `cmd.newQueryBuilder()` — for concurrent queries on the same connection
- **From explicit SchemaGraph:** `new QueryBuilder(graph)` — pass connection explicitly to execute methods

**SELECT:**

| Method | Description |
|---|---|
| `select(String tableColumn)` | Add `table.column`, `table.column AS alias`, or `FUNC(table.column)` |
| `select(String... tableColumns)` | Add multiple columns |
| `distinct()` | Enable `SELECT DISTINCT` |

**Aggregate Helpers:** `selectCount()`, `selectSum()`, `selectAvg()`, `selectMin()`, `selectMax()` — each with optional alias parameter.

**WHERE:**

| Method | Description |
|---|---|
| `where(String condition, Object... params)` | Add condition (multiple calls combined with AND) |

**OR / AND Grouping:**

| Method | Description |
|---|---|
| `startOr()` / `endOr()` | Begin/end an OR group — conditions inside are joined with OR |
| `startAnd()` / `endAnd()` | Begin/end an AND group (useful inside OR groups) |

Empty OR/AND groups are silently omitted. Example:
```java
conn.newQueryBuilder()
    .select("employee.first_name", "employee.last_name")
    .startOr()
        .where("employee.department_id = ?", 10)
        .where("employee.department_id = ?", 20)
    .endOr()
    .where("employee.active = 'Y'")
    .fetchAll();
// WHERE (employee.department_id = ? OR employee.department_id = ?) AND employee.active = 'Y'
```

**Subqueries:** `whereIn()`, `whereNotIn()`, `whereExists()`, `whereNotExists()` — each accepting either a QueryBuilder subquery or raw SQL with parameters.

**ORDER BY:** `orderBy(tableColumn)` (ascending), `orderByDesc(tableColumn)` (descending).

**GROUP BY / HAVING:** `groupBy(tableColumn)`, `having(condition, params...)`.

**Explicit Joins:** `join()`, `leftJoin()`, `rightJoin()` — each with variants for single-column, composite, and aliased joins. Explicit join target tables are excluded from automatic join resolution. Required for self-joins and choosing a specific FK path when multiple exist.

Self-join example:
```java
conn.newQueryBuilder()
    .select("employee.first_name")
    .select("mgr.first_name AS manager_name")
    .join("employee", "manager_id", "employee", "employee_id", "mgr")
    .fetchAll();
```

**CTEs (Common Table Expressions):** `with(name, rawSQL, params...)` or `with(name, QueryBuilder)`. CTE parameters appear before WHERE parameters in the final parameter list.

**UNION:** `union(QueryBuilder)` (removes duplicates), `unionAll(QueryBuilder)` (keeps duplicates). ORDER BY and LIMIT on a UNION apply to the combined result.

**LIMIT:** `limit(int max)` — database-adapted via `Connection.limit()`.

**Build & Execute:** All execution methods come in three forms (no-arg using stored connection/command, explicit Connection, explicit Command):

| Method | Description |
|---|---|
| `build()` | Generate SQL string; populates `getParameters()` |
| `getParameters()` | Ordered `?` placeholder values (call after `build()`) |
| `fetchAll()` | Execute and return `List<Record>` |
| `fetchOne()` | Execute and return first `Record` or null |
| `fetchAllJSON()` | Execute and return `JSONArray` |
| `query()` | Execute and return `Cursor` |

### Connection and Command Integration

`Connection.newQueryBuilder()` creates a QueryBuilder using the connection's lazily-built schema graph. `Command.newQueryBuilder()` creates a QueryBuilder bound to a specific command for concurrent query scenarios.

**When to use Connection vs Command:**
- Use `conn.newQueryBuilder()` for isolated, one-shot queries (the common case)
- Use `cmd.newQueryBuilder()` when iterating over one query's results while executing another on the same connection

### How Join Path Finding Works

1. Collect all distinct tables mentioned in the query (from SELECT, WHERE, ORDER BY, GROUP BY, HAVING)
2. Pick the root table (first WHERE table, or first SELECT table)
3. For each remaining table, run BFS from already-connected tables to find shortest path
4. Merge overlapping paths. If any table is unreachable, throw `SQLException`

Auto-discovered joins are always `INNER JOIN`. Explicit joins use the specified type.

### Edge Cases and Limitations

- Tables with no FK path: `build()` throws `SQLException`
- Composite foreign keys: fully supported
- Self-joins: supported via explicit `join()` with alias
- Multiple FK paths between two tables: auto-join picks first found; use explicit `join()` to override
- Schema-qualified table names: supported
- FULL OUTER JOIN and INTERSECT/EXCEPT: not supported; use raw SQL

### Performance

SchemaGraph from the database takes about 1-3 seconds for 300 tables (one-time); from a cache file, sub-millisecond. Path finding is sub-millisecond for 300 nodes; memory is under 1 MB for 300 tables. A SchemaGraph is safe for concurrent reads after construction.

## Report & Export Capabilities

- **PDF Reports**: Full-featured reports with Groff
  - Page numbering
  - Headers/footers
  - Tables and formatting
- **CSV Export**: Direct CSV file generation
- **Temporary File Management**: Automatic cleanup of generated files

## Deployment

- Development runs separate frontend/backend servers with hot reload of `src/main/backend/` (see Hot Reload).
- Production is a WAR in a standard servlet container, which also serves the static frontend files. Frontend and backend are same-origin by default; a separated deployment sets `SystemInfo.backendUrl` (see CORS).

## Frontend Components

### Component Documentation
The file `Kiss/src/main/frontend/kiss/component/components.js` serves as the JSDoc documentation for all components under the `Kiss/src/main/frontend/kiss/component/` directory. Each component's API (methods, attributes, events) is documented there. When a component implementation is changed, `components.js` must be updated to reflect the change.

### Custom HTML Tags
The framework provides custom HTML components that should be used:
- `<text-input>` - Text input field
- `<drop-down>` - Dropdown select; type-to-filter: while focused, open or closed, typing narrows the list to labels containing the typed text (matched anywhere, case-insensitive), Backspace edits the sequence, Escape erases it and restores the full list and prior selection; the index-based API always sees the complete list. Mouse/keyboard opens (click, Space, Alt+Down, F4) show a Kiss-drawn list (`.kiss-dropdown-list`, one shared element on the body) instead of the browser's pop-up, because the browser delivers no keystrokes to the page while its own pop-up is open; touch input keeps the native picker
- `<combo-box>` - Editable dropdown (Windows-style combobox; pick from the list or type free text). Typing opens the list and narrows it to labels containing the typed text anywhere (case-insensitive); empty text shows all, no match closes the list. The arrow button and clicking into the field show the FULL list (exact-match highlighted); ArrowDown/ArrowUp (open or closed) show and navigate only the items matching the current text and never widen to the full list (empty text = all, no match = stays closed); Enter/Escape act on the shown items only. Programmatic `setValue`/`setText`/`clear` never open or filter the list. `getValue`/`getData`/list highlight resolve the field text to an item by label case-insensitively (exact-case match preferred; `setValue` matches item values exactly, `isDirty` stays case-sensitive, the displayed text is never rewritten). Custom Kiss-drawn `<ul>` list, not a native datalist
- `<push-button>` - Button element
- `<popup>` - Modal dialog
- `<popup-title>` - Popup header
- `<popup-body>` - Popup content area
- `<text-label>` - Text label
- `<date-input>` - Date picker
- `<time-input>` - Time picker
- `<numeric-input>` - Number input
- `<check-box>` - Checkbox control
- `<radio-button>` - Radio button
- `<list-box>` - List selection; same type-to-filter behavior as `<drop-down>` (a `multiple` list only narrows what is shown and leaves all selections alone); `readOnly()` is enforced: neither the keyboard nor a row click changes the selection, scrolling still works
- `<file-upload>` - File upload control
- `<search-input>` - Search field with a built-in clear button and optional result list
- `<smart-chooser>` - Select that auto-switches to a chooser-button + async selection function when its item count is too large for a usable drop-down (also handles zero/one-item cases); low-level and high-level (`setup`/`run`) APIs; the chooser button's appearance (`.btn-smart-chooser`) is not styled by the framework and must be supplied by the application

### Frontend Utilities
- **Server.call()** - Make JSON-RPC calls to backend services. While a `call`, `binaryCall` or `fileUploadSend` is in progress (`Utils.suspendDepth` > 0), clicks on every `<push-button>` and grid row double-clicks are deliberately ignored (not queued), which prevents double submission; keep this protection. `callQuiet` does not suspend. A browser test must wait for the screen's loading calls to finish before clicking
- **Utils.popup_open()** - Open popup dialogs
- **Utils.popup_close()** - Close popup dialogs
- **Utils.showMessage()** - Show message dialogs
- **Utils.yesNo()** - Show confirmation dialogs
- **Utils.loadPage()** - Load screen content
- **$$()** - Get component by ID (similar to jQuery)
- **AGGrid** - Data grid integration

### Grid Column Configuration
- Column widths can be specified as pixels (e.g., `width: 200`)
- Custom cell renderers supported (e.g., for formatting Yes/No display)

### AGGrid Server-Side Sorting (`setServerSort` / `setSortIndicators`)
For grids showing a capped subset of server rows, where sorting in the browser would be wrong:
- `grid.setServerSort(fn)` - a header click (or Enter on a focused header) calls `fn(colId)` and does **not** sort. Every column is clickable except those with `sortable: false` (and column groups). Works before or after `show()`; falsy `fn` turns it off. The grid never reorders rows: they display in the order added.
- `grid.setSortIndicators([{field, asc}, ...])` - shows ag-grid's sort arrows in priority order (ag-grid numbers them when there is more than one); `null`/`[]` clears. Fields with no column or a hidden column are ignored. Never calls `fn`, never reorders.
- The screen owns the policy (primary column, direction toggle) and re-queries the server, then calls `setSortIndicators`.
- Mechanism: a capture-phase click/keydown listener on the grid div swallows header clicks; `postSortRows` restores add order (needed because applying column state to show the arrow would otherwise sort client-side); `setServerSort` swaps in copies of the column defs with `sortable: true`.
- Works with ag-grid 30 (`columnApi`) and 32+ (`api.applyColumnState`); `columnApi_()` picks the right one. Note `Column.isSortable()` is absent in 30, so read `getColDef().sortable`.
- ag-grid 30 columns default to not sortable; grids that never call these methods are unchanged.

### AGGrid Options
- `grid.setGridOption(name, value)` sets any ag-grid option, before or after `show()`. Never assign to `grid.gridOptions`: ag-grid copies the options at creation and ignores later assignments.
- `grid.setColumns(columnDefs)` replaces the columns and keeps the rows.
- `AGGrid.setDefaults({themeClass, minHeight, gridOptions})`, called once before the first grid, sets the theme class, the height of a grid whose div has none (0 = leave it), and ag-grid options for every grid of the application.

### Design Tokens (`--kiss-ui-*` CSS Custom Properties)

`kiss/Utils.css` declares a `:root { --kiss-ui-bg, --kiss-ui-soft-bg, --kiss-ui-ink, --kiss-ui-muted, --kiss-ui-ring, --kiss-ui-ring-strong, --kiss-ui-accent(-soft), --kiss-ui-success/warning/error(-soft), --kiss-ui-radius, --kiss-ui-shadow(-hover) }` block, and every one of the component-library controls (`panel-card`, `menu-button`, `section-title`, `segmented-control`, `search-input`, `accordion`, `badge-chip`, `avatar`, `toast`) reads its colors/surfaces through `var(--kiss-ui-*)` rather than hardcoding them. Because `kiss/Utils.css` is unconditionally loaded by `bootstrap.js` (`addStylesheet("kiss/Utils.css")`) for every stock Kiss app — before any application CSS runs — these tokens are always defined with sane, fully opaque light-theme defaults. **A brand-new Kiss application that supplies zero application-specific CSS renders every one of these components correctly out of the box**; no application theme file is required to make them legible/opaque. There is no separate `theme/default-theme.css` (or similar) file in the framework itself — all of it lives in `Utils.css`'s own `:root` block. A `kiss/` tree that lacks this block, or lacks `Utils.css` entirely, predates or has drifted from the current component library and needs to be re-synced from the framework source rather than patched locally.

**Pattern for components that read these tokens:**
- Rely on the `:root` guarantee as the *primary* mechanism — don't redefine or duplicate `--kiss-ui-*` values in component-specific CSS.
- Give `var(--kiss-ui-*, <literal-default>)` an inline fallback on any declaration where an unexpectedly-missing token would break **function** rather than mere appearance — chiefly an overlay/popover's own background (it must stay opaque so page content underneath can never show through) and text that must stay legible against it. Purely decorative uses (hover tints, ring/shadow accents) don't need an inline fallback, since the framework-wide `:root` guarantee already covers them; adding one to every declaration is needless duplication.
- When one rule reads a token to control an element's appearance in its default state, and a *different* rule hardcodes an equivalent literal for another state of the same element (e.g. default vs. `:focus-within`/`:hover`), route both through the same `var(--token, literal)` so the two states can never silently diverge if the token is later re-themed — a hardcoded literal alongside a themed variable is a latent inconsistency even when the two currently render identically.

### Starter Theme (`starter-theme.css`) and Utils.css Namespace Cleanliness

`Kiss/src/main/frontend/kiss/starter-theme.css` is opinionated default styling for **bare, unnamespaced HTML
elements** — plain `input[type=...]`, `textarea`, `label`, and similar raw-markup
selectors with no `kiss-` class and no `--kiss-` custom property involved. It is loaded
by `bootstrap.js`'s `loadUtils()` via `addStylesheet("kiss/starter-theme.css")`,
immediately before `addStylesheet("kiss/Utils.css")`, so a stock application with no
CSS of its own still gets sensible-looking plain form controls out of the box. Because
it has no namespace, it also restyles whatever raw markup the host application writes —
so unlike the rest of the framework's default styling, **an application that owns its
own input styling may simply stop linking this file** (or override it with a
later-loaded application stylesheet) without losing anything else Kiss provides.

This split reflects a firm rule for `kiss/Utils.css` itself: **`Utils.css` is
namespace-clean** — every selector it declares is `kiss-`-prefixed (or scoped under a
`kiss-`-prefixed class/component), and every custom property it declares is
`--kiss-`-prefixed (the `--kiss-ui-*` design tokens above, plus any component-internal
animation/timing tokens a control needs, e.g. a toast or input-clear effect). A `:root`
block is inherently global, so an unprefixed custom property declared there squats on
the host application's custom-property namespace — an app that happens to define its
own same-named variable would silently collide with the framework's. Bare-element
styling — anything that would restyle raw HTML with no `kiss-` involvement at all —
belongs in `starter-theme.css`, never in `Utils.css`. When adding new framework CSS,
classify it this way before deciding which file it goes in.

**`@keyframes` names are global too.** A `@keyframes` identifier lives in the same
global namespace as a class name (CSS has no scoping mechanism for either), so it is
just as capable of colliding with a host application's own animation of the same name.
Every `@keyframes` a component defines must therefore also carry the `kiss-` prefix
(e.g. `kiss-check-fade`), and every `animation` / `animation-name` declaration that
plays it must be updated to match — a mismatch silently animates nothing rather than
throwing, so it is easy to miss without grepping for the old name after a rename. If a
component's `animation-name` ever refers to a `@keyframes` block that has been removed
or commented out, prefer deleting the dead `animation-*` declaration over leaving a
dangling reference (including the stray global name it introduces) or "fixing" it by
reviving a previously-disabled animation — the latter is a behavior change, not a
namespace cleanup.

**Bare state-modifier classes (`has-value`, `is-open`, `is-active`, `is-leaving`, etc.)
and `data-*` styling-hook attributes are allowed to stay unprefixed, but only as long as
every CSS selector that reads them compounds them with a `kiss-`-prefixed class** (e.g.
`.kiss-search-control.has-value`, `.kiss-menu-button.is-open`, never a bare `.has-value`
or `[data-state]` rule on its own). Under that discipline an application's own unrelated
`.has-value`/`.is-open`/etc. class cannot match a Kiss selector, because the compound
requires the Kiss base class too — so the collision risk is theoretical, not real, and
these are intentionally left unprefixed rather than becoming `kiss-has-value` etc. If a
future rule is ever written that matches one of these state classes standalone (no
compounded `kiss-` class in the same selector), that selector becomes a real global leak
and should be fixed at that point — audit for this whenever adding a new state-modifier
class.

**An app-facing class that predates the `kiss-` convention may be relocated instead of
renamed** when application authors are expected to write it by hand in their own markup
(as opposed to a class only ever emitted by framework component JavaScript). Renaming a
class an application's existing HTML already references would silently unstyle that
markup on upgrade; moving the rule to `starter-theme.css` (unnamespaced by design, and
safe for an application to stop linking) preserves compatibility while still keeping
`Utils.css` itself namespace-clean.

## Framework Philosophy

The Kiss Framework emphasizes:
- **Simplicity**: Minimal configuration required
- **Productivity**: Rapid development with hot reload
- **Flexibility**: Multi-language support for services
- **Completeness**: Built-in features for common business needs
- **Performance**: Compiled execution speed with dynamic convenience
- **No HTML/JS Generation**: Backend never generates HTML or JavaScript - clean separation of concerns

## Important Development Notes

### DOM Access Rules

**CRITICAL: DOM access is strictly layered in the Kiss framework:**

1. **Only `DOMUtils.js` is allowed to access the HTML DOM directly** - All direct DOM manipulation (e.g., `element.style`, `element.setAttribute`, `document.getElementById`, etc.) must be done through DOMUtils.
2. **Application code may use `DOMUtils.js`, but should avoid it** - Use the higher-level utilities (the Kiss component APIs) whenever one covers the task; call DOMUtils directly only when none does.
3. **Existing DOMUtils functions must not be changed without explicit approval** - New functions may be added, but existing functions should remain stable to avoid breaking dependent code.

This layered architecture ensures:
- Consistent DOM manipulation across the framework and application code
- Easier maintenance and bug fixes (changes to DOM handling only need to be made in one place)
- Proper abstraction between application code and low-level DOM operations

### Component Element Replacement Pattern (clone-and-replace to shed listeners)

Several components reset an element's event listeners by cloning it (`el.cloneNode(true)`, or the
equivalent `DOMUtils.removeAllListeners(el)` helper) and swapping the clone into the DOM in place
of the original (`el.parentNode.replaceChild(newEl, el)`). `cloneNode` copies DOM attributes and
children but **not** JS properties/expandos attached directly to the node object — so the clone
does not carry the `.kiss` expando that `Utils.replaceHTML` attaches to the original element and
that `$$(id)` reads (`kiss/Utils.js`, `$$()` returns `element.kiss`). Any component that performs
this clone-and-replace must, immediately after the swap:
1. Re-attach the wrapper: `newEl.kiss = <the component's kiss wrapper object>;` so `$$(id)` keeps
   resolving to a live component after the swap.
2. Repoint every closure variable the component's other methods read/write (e.g. a `let el = ...`
   captured once at setup) at the replacement element — not just a `.element` property nobody else
   reads — so calls made after the swap operate on the element actually attached to the DOM rather
   than a stale, detached one.
Both steps matter independently: skipping #1 makes `$$(id)` return `undefined` (a hard crash for
any caller); skipping #2 leaves the component silently reading/writing an orphaned node forever
after the first reset (e.g. `.files` on a stale `<input type="file">` always empty). `SmartChooser`
(`kiss/component/smartChooser/SmartChooser.js`) is the reference implementation — it reassigns its
mutable element variable and does `elmObj.kiss = newElm` at every clone/replace/outerHTML-swap
site. Free-standing helpers that re-query the DOM by id/name on every call instead of caching a
closure reference (e.g. `DOMUtils.RadioButtons.*`, `Utils.showMessage`/`Utils.yesNo`'s modal button
handlers) are not exposed through `$$(id)` and are not subject to this gotcha.

### Shared Singleton DOM Nodes Must Verify Liveness, Not Just "Was It Ever Created"

A component that lazily creates one DOM node shared by every instance (e.g. a single floating
overlay, popover, or list appended directly to `document.body` and reused by whichever instance
opens it next) must check that the cached node is **still attached to the live document** before
reusing it — not merely that a reference to it was ever assigned. The common bug shape is a
module-scope variable (`let sharedEl = null;`) with a creation guard that only tests truthiness:

```javascript
// WRONG — only checks "have we ever made one", not "is it still live"
const sharedNode = function () {
    if (!el) {
        el = DOMUtils.create(...);
        DOMUtils.appendChild(document.body, el);
    }
    return el;
};

// CORRECT — also verify the cached node is still in the live document
const sharedNode = function () {
    if (!el || !DOMUtils.contains(document.body, el)) {
        el = DOMUtils.create(...);
        DOMUtils.appendChild(document.body, el);
    }
    return el;
};
```

A host application can detach a node like this without the component ever being told: any
full-container or `document.body.innerHTML` replacement (a common pattern for whole-page
navigation models) silently orphans it. Once that happens, every later call into the component
keeps reusing the same disconnected node forever — internal state updates "succeed" (attributes
get set, items get rendered into it, flags flip) but nothing is visible, because the node is no
longer part of the document. There is no exception and no console error; the only symptom is that
the control quietly stops doing anything, for the rest of the page session, with no way to
recover short of a full page reload. This is easy to miss in testing because it only reproduces
after the shared node's owning component has been used at least once *and* the host has performed
whatever navigation detaches it — the first use in a session, or a host with no such navigation
model, both look completely fine.

The fix is a liveness check at the point of reuse, using `DOMUtils.contains(container, node)`
(already the idiomatic way to ask "is this node currently inside that container" elsewhere in the
framework) rather than only a not-null/not-undefined test. When the check fails, drop the stale
reference and rebuild exactly as on first use — this is a strict generalization of "create on
first use," not a behavior change, so it costs nothing when the node was never detached. If any
other module-level state tracks "which instance currently owns the shared node" (e.g. which
open popover should close on an outside click), reset that ownership state in the same branch,
since it refers to the node that no longer exists.

This class of bug is specific to a node cached in a **module-level** variable and reused across
every instance of a component — not to a per-instance element a component creates and keeps for
its own lifetime (that element usually gets torn down along with the instance itself, or falls
under the clone-and-replace pattern above). When auditing for it, look for a `let`/`const` holding
an `Element` at the outer scope of a component's IIFE (shared by all instances), guarded only by a
truthiness check before being reused or appended.

### File Restrictions
- **DO NOT MODIFY** files under:
  - `src/main/frontend/kiss/` - Framework components
  - `src/main/core/` - Core framework code
- **SAFE TO MODIFY**:
  - `src/main/backend/` - Application services and business logic
  - `src/main/frontend/` - Application screens (except kiss/ subdirectory)
  - `src/main/precompiled/` - Shared utility classes

### Coding Style
- **If-statement bodies must never appear on the same line as the condition.** Always place the body on the next line (or in a block on the next line). This applies to all Java and Groovy code.
  ```java
  // WRONG
  if (x == null) return;
  if (c == '(') depth++;

  // CORRECT
  if (x == null)
      return;
  if (c == '(')
      depth++;
  // Also correct
  if (x == null) {
      return;
  }
  ```

### Communication Architecture
- Backend and frontend communicate **only through JSON-RPC** (not REST, despite the `/rest` endpoint)
- Backend never generates HTML or JavaScript
- Frontend handles all UI rendering
- Clean separation between backend logic and frontend presentation
- Services are JSON-RPC methods, not REST endpoints

### Service Development Best Practices
- Services require minimal code - just a class with methods
- No configuration files needed for services
- Methods automatically become JSON-RPC endpoints
- Authentication handled automatically by framework
- Don't set database columns that have defaults (e.g., CURRENT_TIMESTAMP)
- Use appropriate data type methods (getString, getInt, getDateTime, etc.)
- **ALWAYS use Kiss framework utilities over standard Java/Groovy alternatives**:
  - Use `org.kissweb.DateTime` for date/time operations instead of `SimpleDateFormat` or `Date.format()`
  - Use `org.kissweb.NumberUtils` for number formatting instead of `DecimalFormat`
  - Use `org.kissweb.FileUtils` for file operations when available
  - The Kiss utilities are designed to work seamlessly with the framework and provide consistent behavior

### Precompiled Utilities Directory
The `src/main/precompiled/` directory is for shared Java utility classes that need to be accessible throughout the application:
- Place reusable Java utilities here to avoid code duplication
- Classes are automatically compiled by `./bld -v build` to `work/exploded/WEB-INF/classes/`
- Ideal for common functions like UUID generation, data formatting, validation utilities
- **IMPORTANT**: Classes must have a package declaration to be accessible from Groovy services
  - Classes in the default package (no package declaration) cannot be accessed from packaged Groovy services
  - This is a Java/Groovy language restriction, not a Kiss framework limitation
- Recommended approach: Create your own package structure (e.g., `io.yourcompany.utils`)
- Directory structure must match package declaration:
  - Example: `package io.yourcompany;` requires file at `src/main/precompiled/io/yourcompany/ClassName.java`
- After adding new classes, run `./bld -v build` to compile them
- Access from Groovy services via standard import:
  ```groovy
  import io.yourcompany.utils.UUIDGenerator
  String id = UUIDGenerator.generateModifiedUUID()
  ```

### Groovy-Specific Notes
- Parentheses can be omitted for single statement blocks
- Safe navigation operator `?.` useful for null handling
- UUID generation: `UUID.randomUUID().toString()`
- File operations:
  - Use simple loops instead of closure-based filters to avoid type conversion issues
  - Example - listing files:
    ```groovy
    File[] allFiles = dir.listFiles()
    List<File> sqlFiles = []
    for (File file : allFiles) {
        if (file.isFile() && file.getName().endsWith(".sql"))
            sqlFiles.add(file)
    }
    ```
  - Sorting with closures works well:
    ```groovy
    sqlFiles.sort { File a, File b ->
        Long.compare(b.lastModified(), a.lastModified())
    }
    ```

### Component Usage
- Use framework-provided custom HTML tags
- Access components with `$$('component-id')`
- Component methods:
  - `.getValue()` - Get component value
  - `.setValue()` - Set component value
  - `.clear()` - Clear component
  - `.enable()` / `.disable()` - Enable/disable component
  - `.isError()` - Validate and show error if invalid
  - `.focus()` - Set focus to component
  - `.onChange()` - Set change event handler (capital C, not onchange)
  - `.onCChange()` - Set immediate (per-change) change event handler
  - `.add(value, label)` - Add items to list-box or drop-down components
  - `.onclick()` - Set click event handler for buttons

### Event Handling
- **ALWAYS use Kiss component methods for events, not native DOM methods**:
  - Use `.onChange()` not `addEventListener('change', ...)`
  - Use `.onclick()` not `addEventListener('click', ...)`
  - These Kiss methods handle events consistently across the framework
  - Example for list-box selection:
    ```javascript
    $$('list-id').onChange(() => {
        const selected = $$('list-id').getValue();
        // handle selection
    });
    ```

### Input Control Change Events: `onCChange` vs `onChange`

Every text-style input control (`text-input`, `textbox-input`, `numeric-input`,
`date-input`, `native-date-input`, `time-input`, `duration-input`, `combo-box`)
offers two change callbacks, and they answer two different questions:

| Method | Underlying DOM event | Fires |
|---|---|---|
| `onCChange(fun)` | `input` | on **every** user-driven value change, as it happens |
| `onChange(fun)` | `change` | once the value is committed, i.e. on blur for a text field |

`onCChange` is built on the native `input` event, which the browser fires for
*every* way a user can change a field's value: typing, Backspace/Delete, paste
(keyboard shortcut **or** context menu), cut, drag-and-drop, browser
autofill/autocomplete, and — for `native-date-input` — the date picker. It is
therefore the correct hook for anything that must track the field live, such as
enabling a Save button as soon as the form becomes complete. A handler wired to
keystrokes alone would miss autofill, which typically fills several fields at
once with no keystroke at all, leaving a screen showing filled-in fields and a
still-disabled button.

Rules the controls guarantee:

- `fun` is called exactly **once** per change and is passed the control's value
  (`getValue()`, or `getIntValue()` for the date controls) — never twice for one
  keystroke.
- Keys that do not change the value (arrows, Tab, Shift, **Enter**) do not call
  it; the `input` event does not fire for them, so `Enter` reaches `onEnter` and
  not `onCChange`. The exception is `textbox-input`, where `Enter` inserts a
  newline: that is a real value change, so `input` fires and `onCChange` is
  called once, exactly as for any other edit.
- The control's own normalization runs **first**, so `fun` always sees the
  cleaned value — `text-input`'s `upcase`/`forceASCII`/leading-whitespace strip,
  `numeric-input`'s and `date-input`'s character filtering, `time-input`'s and
  `duration-input`'s format filtering.
- `onCChange(null)` removes the callback, and calling `onCChange` again replaces
  the previous callback rather than adding a second one.
- A user-driven change also sets the unsaved-changes flag
  (`Utils.someControlValueChanged()`), autofill and paste included.
  Programmatic `setValue()` does not fire `input`, so it neither calls `fun` nor
  sets the flag — which is what makes the flag mean "the *user* changed
  something".

**A screen that re-hooks `'input'` on one of these controls takes over that
event.** `DOMUtils.on(el, event, handler)` keeps at most one handler per
element/event pair and silently replaces any previous one, and these controls
own their element's `input` event. Screen code doing
`DOMUtils.on(id, 'input', ...)` — e.g. to reject characters the control has no
attribute for — therefore detaches the control's normalization and its
`onCChange` callback, and must take over whatever of those it still needs. The
unsaved-changes flag is only partly lost: the control's `keyup` handler is
untouched and still sets it for keystrokes (typed characters, Backspace/Delete,
and a Ctrl+V paste), but a change arriving with no keystroke at all — autofill,
a context-menu paste or cut, a drag-and-drop — no longer sets it.

### numeric-input: zero versus empty

The text in a `numeric-input` is the truth: blank means nothing entered. `getValue()` returns 0 for both blank and zero, so use `isEmpty()` (true when the text is blank after trimming) to tell them apart. Without `show-zero`, program-set zeros (`setValue(0)`, `setValue(null/''/undefined)`, `clear()`) display blank; a zero the user types stays (formatted per decimal places/comma/dollar) when the box loses focus. `setValueShowZero(val)` is `setValue` that displays a zero for that one call (null/undefined/'' still blank). With `show-zero` the box starts at and always shows 0. `isError` treats `required` as `getValue()` being 0, so a typed zero fails `required` just like a blank box.

### Dropdown Default Values
- When populating dropdowns that require a selection, use "(select)" as the default text instead of blank
- Example:
  ```javascript
  $$('dropdown-id').clear();
  $$('dropdown-id').add('', '(select)');  // Empty value with "(select)" display text
  for (let item of items)
      $$('dropdown-id').add(item.value, item.label);
  ```
- This provides better UX by clearly indicating that a selection is required

### Popup Sizing
- Specify both height and width attributes
- Size appropriately for content - avoid excess whitespace
- Test different screen sizes for responsive behavior

### Date and Time Utilities

Kiss provides three main utility classes for date and time manipulation:

#### DateUtils (org.kissweb.DateUtils)
Handles dates represented as integers in YYYYMMDD format:
- `DateUtils.toInt(Date)` - Convert Date object to YYYYMMDD integer
- `DateUtils.toDate(int)` - Convert YYYYMMDD integer to Date object
- `DateUtils.today()` - Get current date as YYYYMMDD integer
- `DateUtils.format(String fmt, int dt)` - Format date with custom pattern
- `DateUtils.addDays(int dt, int n)` - Add/subtract days from date
- `DateUtils.year(int)`, `month(int)`, `day(int)` - Extract date components

#### TimeUtils (org.kissweb.TimeUtils)
Handles times represented as integers in HHMM format:
- `TimeUtils.now()` - Get current time as HHMM integer
- `TimeUtils.formatMilitary(int)` - Format as "HH:MM" (24-hour)
- `TimeUtils.formatAMPM(int)` - Format as "H:MM AM/PM"
- `TimeUtils.parse(String)` - Parse time string to HHMM integer
- `TimeUtils.hour(int)`, `minutes(int)` - Extract time components

#### DateTime (org.kissweb.DateTime)
Wrapper around Java's ZonedDateTime for combined date/time operations:
- `new DateTime(Date)` - Create from Date object
- `getIntDate()` - Get date portion as YYYYMMDD integer
- `getIntTime()` - Get time portion as HHMM integer
- `getDate()` - Convert back to Date object
- `format()` - Format as "MM/dd/yyyy h:mm a" (instance, hard-coded pattern)
- `format(String pattern)` - Format using caller-supplied pattern, e.g. `new DateTime().format("MM/dd/yyyy h:mm:ss a")`
- `addDays(int)`, `addHours(int)`, `addMinutes(int)` - Date/time arithmetic

**Common Pattern for Date to Time Conversion:**
```java
// Convert a Date object to HHMM integer format
Date myDate = ...;
DateTime dt = new DateTime(myDate);
int timeHHMM = dt.getIntTime();  // Returns time as HHMM integer

// Alternative using Calendar directly (if DateTime is not suitable)
Calendar cal = Calendar.getInstance();
cal.setTime(myDate);
int timeHHMM = cal.get(Calendar.HOUR_OF_DAY) * 100 + cal.get(Calendar.MINUTE);
```

### NumberFormat (org.kissweb.NumberFormat)

Utility class (private constructor, all static methods) for advanced numeric formatting. Converts doubles into formatted strings with fine-grained control over base, width, decimal places, and display options.

#### Key Methods

**`Formatb(double num, int base, String msk, int wth, int dp)`** - Full-featured formatter supporting any numeric base (2-36).
- `num` - the number to format
- `base` - numeric base (2=binary, 8=octal, 10=decimal, 16=hex, etc.)
- `msk` - format mask string combining any of these flags:
  - `B` = blank if zero (returns spaces)
  - `C` = add commas (or grouping separators)
  - `L` = left justify
  - `P` = parentheses around negative numbers (accounting style)
  - `Z` = zero fill
  - `D` = floating dollar sign
  - `U` = uppercase letters (for hex digits etc.)
  - `R` = append percent sign
- `wth` - total field width (0 = auto-size)
- `dp` - decimal places (-1 = auto-detect)
- Returns asterisks (`***`) if the number cannot fit in the specified width

**`Format(double num, String msk, int wth, int dp)`** - Convenience wrapper for base-10 formatting. Equivalent to `Formatb` with `base=10`.

**`FormatVWF(double n, String fmt, int wth, int dec)`** - Variable Width Format. Formats the number and adds extra spaces to account for comma positions, enabling visual alignment of columns in reports where some values have commas and others do not.

#### Usage Examples
```java
// Currency with commas, parentheses for negatives, dollar sign, 12-char width, 2 decimals
NumberFormat.Format(-12345.348, "CDP", 12, 2);   // "($12,345.35)"

// Simple comma and dollar sign formatting
NumberFormat.Format(12345.146, "CD", 10, 2);     // "$12,345.15"

// Left-justified with dollar sign
NumberFormat.Format(125.146, "CDL", 10, 2);      // "$125.15   "

// Auto width and auto decimal places
NumberFormat.Format(1236354545.146, "CD", 0, -1);

// Zero-filled with commas and parentheses for negatives
NumberFormat.Format(-5.146, "ZCP", 10, 2);       // "(00005.15)"
```

#### Key Behaviors
- Rounds the number to the specified decimal places before formatting
- If the formatted number exceeds the field width, it progressively drops formatting elements in order: leading zero, dollar sign, commas, parentheses, percent sign. If it still does not fit, returns asterisks (`***`)
- Supports numeric bases 2 through 36 using digits 0-9 and letters a-z
- `FormatVWF` doubles spaces and adds leading spaces equal to the comma count, enabling consistent visual alignment in tabular or report output

## Logging

Kiss uses **Log4j 2.x** for all logging. The framework uses the modern log4j 2.x API throughout.

### Required Imports
```java
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
```

### Logger Declaration
```java
private static final Logger logger = LogManager.getLogger(YourClass.class);
```

### Logging Methods
```java
logger.trace("Trace message");
logger.debug("Debug message");
logger.info("Info message");
logger.warn("Warning message");
logger.error("Error message");
logger.error("Error with exception", exception);
logger.fatal("Fatal message");
```

### Setting Log Level Programmatically
To change log levels at runtime, use `Configurator`:
```java
import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.core.config.Configurator;

// Set level for a specific logger
Configurator.setLevel(logger, Level.ALL);
Configurator.setLevel(logger, Level.DEBUG);
Configurator.setLevel(logger, Level.INFO);
```

### Log4j JARs
The framework includes:
- `log4j-api` and `log4j-core` (2.x), under `libs/` (versions are in `KissTasks.java`)

**Note:** Do NOT use the old log4j 1.x API (`org.apache.log4j.*`) or Java util logging (`java.util.logging.*`).

## Browser Back Button and Reload Prevention

The Kiss framework provides `DOMUtils.preventNavigation()` to prevent accidental browser back button usage and page reload/close.

### DOMUtils.preventNavigation(isActive, onBack)

**Parameters:**
- `isActive` (Function) - Returns `true` when navigation protection should be active
- `onBack` (Function, optional) - Called when the back button is pressed while active

**What it does:**
- Pushes a history entry and adds a `popstate` listener to intercept the browser back button. When triggered and `isActive()` returns true, pushes a new state to maintain protection and calls `onBack`.
- Uses `beforeunload` listener to show the browser's built-in "Leave site?" warning on page reload or close when `isActive()` returns true.

**Chrome user activation limitation:** Chrome blocks all script-based navigation prevention (pushState in popstate handlers, beforeunload dialogs, and Navigation API intercept) until the page has received a "user gesture" (click, keypress, or touch). This is enforced at the browser engine level and cannot be bypassed by any JavaScript technique. On a brand new tab before any interaction, the back button and reload cannot be prevented. After the user's first click or keypress anywhere on the page, full protection activates.

**Usage:**
```javascript
DOMUtils.preventNavigation(
    function () { return true; },
    function () {
        Utils.yesNo('Confirm', 'Are you sure you want to logout?', function () {
            Server.logout();
        });
    }
);
```

## Dialog Components

### Utils.yesNo() - Confirmation Dialog
Located in `Utils.js`, the `yesNo()` method displays a draggable confirmation dialog with "Yes" and "No" buttons.

**Usage:**
```javascript
Utils.yesNo('Title', 'Question text', yesFun, noFun);
```

**Parameters:**
- `title` (string): Text displayed in the dialog header
- `message` (string): The question or prompt shown to the user
- `yesFun` (function, optional): Callback executed if user clicks "Yes"
- `noFun` (function, optional): Callback executed if user clicks "No"

**Returns:** Promise that resolves when dialog is closed

**Implementation Notes:**
- Creates modal DOM structure if it doesn't exist (id: `yesno-modal`)
- Dialog is draggable via `Utils.makeDraggable()`
- Mobile-responsive: adjusts width based on screen size
- Uses custom CSS classes: `kiss-msg-modal`, `kiss-msg-modal-content`, `kiss-msg-modal-header`, etc.

### Utils.makeDraggable() - Draggable Windows
Makes a window or dialog draggable by the header/title bar.

**Usage:**
```javascript
Utils.makeDraggable(headerElement, contentElement);
```

**Parameters:**
- `header` (DOM Element): The element to use as drag handle (typically the title bar)
- `content` (DOM Element): The element to be moved when dragging

**IMPORTANT:** Both parameters must be DOM elements, not string IDs. Use `DOMUtils.getElement()` to get element references:
```javascript
Utils.makeDraggable(
    DOMUtils.getElement('header-id'),
    DOMUtils.getElement('content-id')
);
```

**Implementation Details:**
- Uses the Pointer Events API (`pointerdown`/`pointermove`/`pointerup`/`pointercancel`) so mouse, touch, and pen input are all handled by a single code path
- Calls `header.setPointerCapture(e.pointerId)` on `pointerdown` so all subsequent move/up events are delivered to the header element even when the pointer crosses into a child iframe; without capture, crossing into an iframe causes the parent document to lose mouse events and the drag "sticks" after the button is released
- `setPointerCapture` is guarded (`if (header.setPointerCapture)`) for safety, though all target browsers (Chrome, Firefox, Safari, Edge) support it
- Sets `header.style.touchAction = 'none'` to suppress browser pan/scroll gestures while dragging on touch devices — this is the mechanism to use, not a `touchstart` `e.preventDefault()` handler
- Sets cursor style to 'all-scroll' on header
- Stores per-drag handler references and removes them in `endDrag` (called on both `pointerup` and `pointercancel`) to prevent listener accumulation across repeated drags
- Calls `header.releasePointerCapture(e.pointerId)` in `endDrag` to cleanly release capture
- Guards `isPrimary` so multi-touch sequences (second finger down) do not start a second drag

## Script Loading Order

The boot chain is: the inline **kernel** in `index.html` → `kiss/bootstrap.js` → `loadUtils()`. The kernel only ensures freshness and loads `bootstrap.js` (see [Cache Busting](#cache-busting-force-refresh-every-file-on-upgrade)); `bootstrap.js` does the actual ordered loading and defines the global loaders:
- `getScript(url)` - Loads a single script file (version-busted; returns a Promise)
- `getScripts(urls)` - Loads multiple scripts **in parallel** via `Promise.all()`

### Correct Loading Pattern (`loadUtils` in `bootstrap.js`)

```javascript
async function loadUtils() {
    addStylesheet("normalize.css"); ...                 // stylesheets (busted)
    await getScripts(["lib/ag-grid-...js", "lib/ckeditor.js"]); // libs BEFORE AGGrid.js/Editor.js
    await getScript("SystemInfo.js");                   // config (needed by AppState.init)
    SystemInfo.softwareVersion = window.KissVersion;    // mirror meta values for back-compat
    SystemInfo.controlCache    = window.KissCacheOn;
    await getScript("kiss/DOMUtils.js");                // DOMUtils BEFORE Utils.js
    await getScript("kiss/AppState.js");                // AppState BEFORE Server.js uses it
    AppState.init();
    await getScripts(["kiss/Utils.js", ..., "kiss/Server.js", "kiss/Router.js", "kiss/AGGrid.js", "kiss/Editor.js", ...]);
    await getScript("routes.js");                       // routes BEFORE index.js calls Router.start()
    getScript("index.js");
}
```

**Ordering constraints that matter:**
- `getScripts()` loads in parallel, not sequentially — anything with a load-time dependency must be in an earlier `await`.
- **DOMUtils before Utils.js** — Utils.js checks for the DOMUtils object at load time; otherwise "DOMUtils object not found".
- **Third-party libs before `AGGrid.js`/`Editor.js`** (the kiss wrappers reference the lib globals).
- **`SystemInfo.js` before `AppState.init()`** (reads `SystemInfo.stateStore`); **`AppState.js` before `Server.js`** (the `uuid` getter); **`routes.js` before `index.js`** (`Router.start()`).

## Login Form Structure

To prevent browser warnings about password fields not being in forms, login pages must wrap input fields in a `<form>` tag:

**Pattern:**
```html
<form onsubmit="return false;" autocomplete="on">
    <text-input id="username" required autocomplete="username"></text-input>
    <text-input id="password" required password autocomplete="current-password"></text-input>
    <push-button id="login">Login</push-button>
</form>
```

**Key Points:**
- `onsubmit="return false;"` prevents actual form submission (login is handled via JavaScript)
- `autocomplete="on"` on form enables browser password manager
- `autocomplete="username"` on username field helps password managers identify the username
- `autocomplete="current-password"` on password field for existing credentials
- The TextInput component passes through the `autocomplete` attribute to the underlying `<input>` element

**Files with login forms:**
- `/src/main/frontend/login.html` - Desktop login page
- `/src/main/frontend/mobile/login.html` - Mobile login page

## Popup Structure Requirements

The `Utils.popup_open()` function requires popups to have exactly TWO direct children:
1. `<popup-title>` - Header element containing the popup title
2. `<popup-body>` - Body element containing the popup content

### Correct Structure
```html
<popup id="my-popup">
    <popup-title>Popup Title</popup-title>
    <popup-body>
        <!-- popup content here -->
    </popup-body>
</popup>
```

### Common Mistake (Causes Errors)
```html
<!-- WRONG: Single wrapper div causes "Cannot set properties of undefined" error -->
<popup id="my-popup">
    <div class="kiss-popup-content">
        <!-- This single wrapper div breaks the popup -->
    </div>
</popup>
```

### Usage
```javascript
Utils.popup_open('my-popup');   // Open popup
Utils.popup_close('my-popup');  // Close popup
```

### Popup Control Behavior After Close

**IMPORTANT: Popup controls remain valid after the popup is closed.**

When `Utils.popup_close()` is called, the popup is hidden but the DOM elements are not destroyed. This means:

- All controls and DOM elements within the popup remain accessible and valid
- Values can be read from popup controls even after the popup has been closed
- Control references (e.g., `$$('popup-control-id')`) continue to work
- The popup's DOM structure is preserved in the document

**Example:**
```javascript
// Open popup and let user interact
Utils.popup_open('my-popup');

// Later, close the popup
Utils.popup_close('my-popup');

// Controls are still accessible - values can be retrieved
const selectedValue = $$('popup-select').getValue();  // This works!
const inputText = $$('popup-input').getValue();        // This works too!
```

This behavior is useful for:
- Reading user selections after closing a popup
- Preserving state between popup open/close cycles
- Avoiding unnecessary re-initialization of controls

## DateTime Formatting

### Backend DateTime Formats
The backend may return datetime values in different formats:
- **Epoch milliseconds**: Large numbers like 1737292576000 (milliseconds since Jan 1, 1970)
- **Date integer**: YYYYMMDD format (e.g., 20260119)
- **Time integer**: HHMM format (e.g., 1430 for 2:30 PM)
- **DateTime integer**: YYYYMMDDHHMM format (e.g., 202601191430)

### Correct Approach
Always use `DateTimeUtils.formatDate()` to format datetime values:
```javascript
const formattedDateTime = DateTimeUtils.formatDate(msg.dateTime);
```

This method automatically detects if input is epoch milliseconds and formats according to user's locale preference.

### Common Mistake (Causes Wrong Dates)
```javascript
// WRONG: Manual substring parsing assumes specific format
// Produces garbage like "49/12/1768" when given epoch milliseconds
const dateTimeStr = msg.dateTime.toString();
const year = dateTimeStr.substring(0, 4);  // Don't do this!
```

## Input Control Styling

### Avoid width: 100% on Input Controls
Do not use `width: 100%` on input controls (textbox-input, text-input, etc.). This can cause layout issues. Use specific pixel widths or other sizing approaches instead.

```html
<!-- WRONG -->
<textbox-input style="width: 100%;"></textbox-input>

<!-- CORRECT -->
<textbox-input style="width: 300px;"></textbox-input>
```

## External File Storage (org.kissweb.database.ExternalFile)

`org.kissweb.database.ExternalFile` lets any row of any SQL table have one or more files
associated with it that live on the filesystem instead of in a database column. The file's
location is always recomputed from the table name, the row's primary key, and (when a row has
more than one associated file) a fictitious field name — nothing about location is ever stored in
the database, so relocating the file store works without touching any row.

**Zero built-in assumptions about configuration or primary-key shape.** Two lambdas must be
registered once at application startup, before any other method on this class is used:

```java
ExternalFile.setRootSupplier(() -> myApp.currentExternalFileRoot());
ExternalFile.setDirectoryMapper((tableName, primaryKey) -> myApp.shardPath(tableName, primaryKey));
```

- `setRootSupplier(Supplier<String>)` — returns the current root directory. Called fresh on every
  path computation (never cached), so a root that legitimately varies at runtime (e.g. per tenant)
  is honored with no extra plumbing.
- `setDirectoryMapper(BiFunction<String,String,String>)` — given a table name and primary key,
  returns the directory (relative to the root) where that row's file(s) live. This is the seam
  that keeps the class free of any primary-key-format assumption; an application with a composite
  or non-numeric key, or that wants a different sharding depth, supplies its own mapping.
  Rows may share a directory: a row's files are recognized by its whole key (followed by `-`, `.` or
  the end of the name), so integer keys of different lengths, such as 1 and 10, do not collide.
- `encodeKeysFor(String tableName)` — call once at startup for every table whose key is free text, before
  it has any files. Otherwise key `A` also claims the files of key `A-B` or `A.B`, and a key with `/` does
  not work. It percent-encodes everything but ASCII letters, digits and `_` in the file name, and the
  directory mapper gets the encoded key. Not needed for integer or fixed-length keys. It is opt-in
  because it changes file names: turning it on for a table that already has files whose keys contain such
  characters loses track of them.
- Calling any other method before both are configured throws `IllegalStateException` naming which
  one is missing.

**Everything else is generic and needs no further configuration**: a `String name` → `(tableName,
fieldName)` registry (`addField`/`get`) for referring to a file type by one logical name;
save/read/delete/exists by string name or by a directly-constructed `ExternalField`; multiple
files per row via the fictitious field name; `saveInputStream` with automatic EXIF-orientation
normalization for uploaded images (delegates to `org.kissweb.Image.getExifOrientation` /
`applyExifOrientation`, so no extra dependency is needed — `metadata-extractor` is already a Kiss
lib); and `getURL`/`getURL2` for producing an HTTP-servable temporary copy (via
`FileUtils.createReportFile`/`getHTTPPath`), `getURL2` using a deterministic destination name with
copy-to-temp-then-atomic-move so concurrent callers can't race.

**Cascade-delete participation** — `ExternalFile.deleteCallback(String, Object)` matches
`Connection.setDeleteCallback`'s `BiConsumer<String,Object>` shape exactly, so an application
wires it in once per connection (`conn.setDeleteCallback(ExternalFile::deleteCallback)`) and then
opts individual tables in, one at a time, via `ExternalFile.cascadeDeleteFor(tableName)`. A table
not opted in is a no-op on delete (logged at DEBUG) — deliberately, so wiring up the callback can
never silently change behavior for a table whose rows have always been deleted without their files
being removed; opting in is a reviewed, per-table decision, not a side effect of the callback
existing. See `Connection.setDeleteCallback`/`Record.delete()` for the mechanics of when the
callback fires (only when the table has a single-column primary key).

**Does not participate in SQL transactions.** A file write/delete happens immediately and
independently of the surrounding database transaction; a rollback does not undo it. An application
needing correctness under rollback must handle that itself (defer the write until after commit, or
tolerate an orphaned file).

File: `src/main/core/org/kissweb/database/ExternalFile.java`. To adapt an application's own external-file utility, follow the same pattern: root lambda + directory-mapper lambda + per-table cascade opt-in.

### Hybrid Inline/External Column Storage (ExternalFile.saveHybridColumn / getHybridColumn)

Everything above is the "virtual column" pattern: no SQL column is involved at all, only a
computed path. `ExternalFile.saveHybridColumn(Connection db, String tableName, String columnName,
String primaryKey, String data)` and `ExternalFile.getHybridColumn(Connection db, String tableName,
String columnName, String primaryKey)` instead back a real, existing `varchar` column: data that
fits in the column is stored in it directly; data too large for the column overflows to an external
file (reusing the same root-supplier/directory-mapper configuration as the virtual-column methods,
with the column name standing in for the fictitious field name), with a sentinel value left in the
column so a single `getHybridColumn` call transparently returns the real value regardless of where
it lives. Use this instead of the virtual-column pattern when a real column already exists (or is
one the schema is willing to add) whose content is normally small but occasionally large; use the
virtual-column pattern when there is no real column at all.

**Threshold: read from metadata, never hard-coded.** The column's declared size is read from JDBC
column metadata through the package-private `Connection.declaredColumnSize(table, column)` (the raw
size, or `NO_SUCH_COLUMN`), the lookup behind the public cached `Connection.getColumnWidth` — the unit
is characters, which is already correct for a database like PostgreSQL where `varchar(n)` is measured
in characters, not bytes. The result is cached in one static map in `Connection` keyed by
`metadataScopeKey|table.column` for the life of the JVM; `ExternalFile` has no cache of its own. A
missing column is an error at the `ExternalFile` level (`SQLException`), which is why it uses the raw
lookup rather than `getColumnWidth` (that one answers "unlimited" for a missing column).
`Connection.getColumnInfo` keeps only the rows whose `TABLE_NAME` equals the requested table: the table
name handed to `DatabaseMetaData.getColumns` is a pattern in which `_` matches any character, so on
PostgreSQL `pw_t` also returned the columns of `pwXt` and the last one silently won.

**Metadata reads are schema-scoped.** Any `DatabaseMetaData` call that takes a table name
(`getColumns`, `getPrimaryKeys`) must be narrowed to the connection's current schema (PostgreSQL) or
catalog (MySQL) via `Connection.metadataScope()`; passing null/null returns the table from every
schema, and in a schema-per-tenant database whichever schema sorts last silently wins. If the
scoped read is empty it falls back to the unscoped call. Any cache of such metadata must include
the scope (`Connection.metadataScopeKey()`), since one `Connection` can switch schemas via
`setSchema` and the JVM-wide caches span tenants. `SchemaGraph` already passes an explicit schema.

**Sentinel and escaping.** A short sentinel (`"\u0001KFX\u0001"`) stored verbatim in the column
means "the data is external." Because real inline data could coincidentally begin with that exact
sequence — or with the escape prefix itself (`"\u0001KFI\u0001"`) — any data starting with either
one is stored with the escape prefix prepended, so it is never misread as the external marker on a
later read; data that doesn't collide with either sentinel is stored completely unescaped, with no
overhead. This makes the round trip exact for every possible input, including a value that merely
looks like the sentinel.

**Transitions and cascade delete.** A later save can flip storage direction either way: going from
external to inline (or saving null/empty) deletes the now-stale external file (harmless no-op if
none exists); going from external to external simply overwrites the same deterministic path. Since
the external file's path is computed the same way as for virtual columns (table name + primary key
+ column name), a table already opted into `cascadeDeleteFor` needs no separate wiring for hybrid
columns — cascade delete removes both kinds of files together.

**Primary key binding.** Both methods require a single-column primary key (`Connection.getPrimaryColumnName`)
and convert the caller's `String primaryKey` to the Java type the key column's JDBC type expects
(`Integer`/`Long`/`BigDecimal` for integer/numeric keys; unchanged `String` otherwise, which is
already correct for character/UUID keys) before binding it — necessary because some databases
(e.g. PostgreSQL) reject a text-typed bind parameter compared against a numeric column.

**Not transactional**, same caveat as the rest of the class — but the file operation (if any) is
deliberately performed *before* the column update, so a failure on the database side leaves at
worst an orphaned/stale external file, never a column pointing at a file that was never written.

**Resolve-from-raw, isExternal, release.** `ExternalFile.resolveHybridColumn(db, table, column, pk,
raw)` turns an already-fetched raw column value into the real data with no SELECT (null -> null;
no leading SOH -> as-is; `INLINE_ESCAPE` prefix -> stripped; `EXTERNAL_MARKER` -> read the file, ""
if missing); `pk` is used only to compute the file path. `getHybridColumn` delegates to it after its
SELECT so they cannot drift. `ExternalFile.isExternal(raw)` is true exactly for the external marker.
`ExternalFile.releaseHybridColumn(db, table, column, pk, nullable)` deletes any external file and
clears the column (NULL if nullable, "" if NOT NULL); `saveHybridColumn(..., null)` stores SQL NULL
and `(..., "")` stores "" exactly as passed, so use release when nullability is what matters.
The PostgreSQL-backed tests are gated by `-Dkiss.test.postgres=true`; the SQLite and no-database tests always run.

**No binary/byte[] variant.** varchar backing implies text, so only a `String` API exists; binary data has no
encoding in the character-counting threshold and sentinel scheme. Base64-encode binary data before
`saveHybridColumn`, or use the pure-external `saveData`/`getBinary` methods.

Documented in the Kiss book, Chapter 23 ("File Handling"), Section 23.7 ("External File Storage"), covering both the
virtual-column and the hybrid-column pattern.

## Configuration Pitfalls

### Empty `application.ini` values must be quoted (`Key = ""`, not `Key =`)

`MainServlet.getEnvironment` is backed by a `java.util.Hashtable`, which throws
`NullPointerException` on a null value. `IniFile.parse` calls `unquote` on each value,
and `unquote("")` returns **null** (an unquoted empty string), whereas `unquote("\"\"")`
returns an empty string. So a bare `Key =` line yields a null that `MainServlet.readIniFile`
tries to `Hashtable.put`, throwing an NPE that aborts `KissInit.init()` — after which the
database is never configured and every service receives a null `Connection` (`db`).

Symptom: at startup `* * * Error executing KissInit.groovy` with a bare
`java.lang.NullPointerException`, and services fail with `Cannot invoke method ... on null
object` (db is null) even though logins appear to "succeed" (the no-database fallback
accepts any credentials).

Fix: always give empty config keys an explicit empty-quoted value:
```ini
ServicePassword = ""    # correct
# ServicePassword =     # WRONG: parses to null -> Hashtable NPE
```
