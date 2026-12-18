/*
 * Copyright 2026 the original author or authors.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package com.apicatalog.tree.io.gson;

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.Reader;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;
import com.google.gson.Gson;
import com.google.gson.GsonBuilder;
import com.google.gson.ToNumberPolicy;
import com.google.gson.TypeAdapter;
import com.google.gson.stream.JsonReader;

/**
 * A {@link TreeParser} reading a JSON document using the Gson streaming API
 * ({@link JsonReader}).
 * <p>
 * The document is read the same way as by the given {@link Gson} instance, e.g.
 * {@code gson.fromJson(json, Object.class)}: numbers are typed by its
 * object-to-number strategy (see {@link GsonBuilder#setObjectToNumberStrategy})
 * and, when the parser creates the {@link JsonReader}, its strictness is
 * applied. With Gson's defaults, all numbers are read as {@link Double}; use
 * {@link LongOrBigNumberStrategy} to keep them exact and typed or
 * {@link ToNumberPolicy#BIG_DECIMAL}.
 * </p>
 * <p>
 * Numbers must be of a type supported by the Tree I/O API:
 * {@link ToNumberPolicy#LAZILY_PARSED_NUMBER} produces Gson's internal
 * {@code LazilyParsedNumber}, which Tree I/O emitters and composers reject.
 * </p>
 */
public final class GsonParser implements TreeParser, TreeProcessor, Closeable {

    private final JsonReader reader;
    private final TypeAdapter<Object> valueAdapter;
    private final Deque<NodeContext> contexts;

    private NodeType nodeType;
    private NodeContext context;

    private Object scalar;

    /**
     * Constructs a new parser reading from the given {@link JsonReader}, typing
     * numbers as the given {@link Gson} instance does. The reader is used as is:
     * create it with {@link Gson#newJsonReader} to apply the instance's strictness.
     *
     * @param reader the Gson JSON reader to read from
     * @param gson   the Gson instance whose settings are used to read values
     */
    public GsonParser(final JsonReader reader, final Gson gson) {
        this(reader, gson, new ArrayDeque<NodeContext>());
    }

    public GsonParser(final JsonReader reader, final Gson gson, final Deque<NodeContext> contexts) {
        this.reader = reader;
        this.valueAdapter = gson.getAdapter(Object.class);
        this.contexts = contexts;
        this.nodeType = null;
        this.context = null;
        this.scalar = null;
        contexts.push(NodeContext.ROOT);
    }

    /**
     * Creates a new parser reading UTF-8 encoded JSON from the given stream,
     * configured as the given {@link Gson} instance.
     *
     * @param is   the input stream to read from
     * @param gson the Gson instance whose settings are used to read the document
     * @return a new parser instance
     */
    public static GsonParser newParser(InputStream is, Gson gson) {
        return newParser(new InputStreamReader(is, StandardCharsets.UTF_8), gson);
    }

    /**
     * Creates a new parser reading JSON from the given reader, configured as the
     * given {@link Gson} instance.
     *
     * @param reader the reader to read from
     * @param gson   the Gson instance whose settings are used to read the document
     * @return a new parser instance
     */
    public static GsonParser newParser(Reader reader, Gson gson) {
        return new GsonParser(gson.newJsonReader(reader), gson);
    }

    @Override
    public Features features() {
        return GsonAdapter.FEATURES;
    }

    @Override
    public Event next() {

        context = contexts.peek();

        if (NodeContext.FIRST_ELEMENT == context) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }

        try {
            return switch (reader.peek()) {
            case BEGIN_OBJECT -> {
                reader.beginObject();
                contexts.push(NodeContext.FIRST_ENTRY_KEY);
                nodeType = NodeType.MAP;
                yield Event.BEGIN_MAP;
            }
            case END_OBJECT -> {
                reader.endObject();
                contexts.pop();
                this.context = contexts.peek();
                nodeType = NodeType.MAP;
                yield Event.END_MAP;
            }
            case BEGIN_ARRAY -> {
                reader.beginArray();
                contexts.push(NodeContext.FIRST_ELEMENT);
                nodeType = NodeType.SEQUENCE;
                yield Event.BEGIN_SEQUENCE;
            }
            case END_ARRAY -> {
                reader.endArray();
                contexts.pop();
                this.context = contexts.peek();
                nodeType = NodeType.SEQUENCE;
                yield Event.END_SEQUENCE;
            }
            case NAME -> {
                if (NodeContext.FIRST_ENTRY_KEY == contexts.peek()) {
                    contexts.pop();
                    contexts.push(NodeContext.ENTRY_VALUE);
                } else if (NodeContext.ENTRY_VALUE == context) {
                    context = NodeContext.ENTRY_KEY;
                } else {
                    throw new IllegalStateException();
                }
                nodeType = NodeType.STRING;
                scalar = reader.nextName();
                yield Event.SCALAR;
            }
            case STRING -> {
                nodeType = NodeType.STRING;
                scalar = reader.nextString();
                yield Event.SCALAR;
            }
            case NUMBER -> {
                nodeType = NodeType.NUMBER;
                scalar = (Number) valueAdapter.read(reader);
                yield Event.SCALAR;
            }
            case BOOLEAN -> {
                nodeType = reader.nextBoolean() ? NodeType.TRUE : NodeType.FALSE;
                yield Event.SCALAR;
            }
            case NULL -> {
                reader.nextNull();
                nodeType = NodeType.NULL;
                yield Event.SCALAR;
            }
            // Gson signals the end of input with END_DOCUMENT, never with null
            case END_DOCUMENT -> {
                nodeType = null;
                context = contexts.peek();
                yield null;
            }
            default -> throw new IllegalStateException(
                    """
                    Unsupported token=%s
                    """.formatted(reader.peek()));
            };
        } catch (IOException e) {
            throw new UncheckedIOException("Failed to read input during parsing", e);
        }
    }

    @Override
    public Number numberValue() {
        return (Number) scalar;
    }

    @Override
    public String stringValue() {
        return (String) scalar;
    }

    @Override
    public byte[] binaryValue() {
        throw new UnsupportedOperationException();
    }

    @Override
    public NodeType nodeType() {
        return nodeType;
    }

    @Override
    public NodeContext context() {
        return context;
    }

    @Override
    public String toString() {
        return GsonParser.class.getSimpleName() + "[context=" + context + ", type=" + nodeType + "]";
    }

    @Override
    public void close() throws IOException {
        reader.close();
    }
}
