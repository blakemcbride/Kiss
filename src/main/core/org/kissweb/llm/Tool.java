package org.kissweb.llm;

import org.kissweb.json.JSONObject;

/**
 * A tool offered to a model: a name, a description and a JSON Schema for its input.  This is the
 * shape the Model Context Protocol uses for a tool ({@code name}, {@code description},
 * {@code inputSchema}).
 *
 * @see ToolChat
 */
public class Tool {

    private final String name;
    private final String description;
    private final JSONObject inputSchema;

    /**
     * Describe a tool.
     *
     * @param name        the name the model uses to request it
     * @param description what it does and when to use it; may be {@code null}
     * @param inputSchema JSON Schema of the input object, or {@code null} for a tool that takes none
     */
    public Tool(String name, String description, JSONObject inputSchema) {
        if (name == null || name.isEmpty())
            throw new IllegalArgumentException("A tool needs a name");
        this.name = name;
        this.description = description == null ? "" : description;
        this.inputSchema = inputSchema != null ? inputSchema
                : new JSONObject().put("type", "object").put("properties", new JSONObject());
    }

    /**
     * Create a tool from an MCP tool descriptor, such as an element of a {@code tools/list} result.
     *
     * @param descriptor an object with {@code name}, {@code description} and {@code inputSchema}
     * @return the tool
     */
    public static Tool fromMCP(JSONObject descriptor) {
        return new Tool(descriptor.getString("name"), descriptor.getString("description"),
                descriptor.getJSONObject("inputSchema"));
    }

    /**
     * The tool's name.
     *
     * @return the name
     */
    public String getName() {
        return name;
    }

    /**
     * The tool's description.
     *
     * @return the description, possibly empty
     */
    public String getDescription() {
        return description;
    }

    /**
     * The JSON Schema of the tool's input.
     *
     * @return the schema
     */
    public JSONObject getInputSchema() {
        return inputSchema;
    }
}
