/*
 * Copyright 2025-2026 the original author or authors.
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
package com.apicatalog.tree.io.jakarta;

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.io.Reader;
import java.math.BigDecimal;
import java.util.ArrayDeque;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;

import jakarta.json.stream.JsonParser;
import jakarta.json.stream.JsonParserFactory;

/**
 * A specialized parser that reads JSON documents using the Jakarta JSON-P
 * streaming API ({@link JsonParser}) and exposes their contents as tree
 * processing events.
 * <p>
 * This class implements {@link TreeParser} and {@link TreeProcessor},
 * maintaining the traversal context while processing the forward-only JSON
 * token stream.
 * </p>
 */
public final class JakartaParser implements TreeParser, TreeProcessor, Closeable {

    private static final BigDecimal LONG_MIN = BigDecimal.valueOf(Long.MIN_VALUE);
    private static final BigDecimal LONG_MAX = BigDecimal.valueOf(Long.MAX_VALUE);

    private final JsonParser parser;
    private final Deque<NodeContext> contexts;

    private NodeType nodeType;
    private NodeContext context;

    /**
     * Constructs a new parser that reads from the specified Jakarta JSON parser.
     *
     * @param parser the Jakarta JSON parser to read from
     */
    public JakartaParser(JsonParser parser) {
        this.parser = parser;
        this.contexts = new ArrayDeque<NodeContext>();
        this.nodeType = null;
        contexts.push(NodeContext.ROOT);
    }

    /**
     * Creates a new parser that reads JSON input from the specified input stream.
     *
     * @param is      the input stream to read from
     * @param factory the Jakarta JSON parser factory
     * @return a new JSON parser
     */
    public static JakartaParser newParser(InputStream is, JsonParserFactory factory) {
        return new JakartaParser(factory.createParser(is));
    }

    /**
     * Creates a new parser that reads JSON input from the specified character
     * reader.
     *
     * @param reader  the character reader to read from
     * @param factory the Jakarta JSON parser factory
     * @return a new JSON parser
     */
    public static JakartaParser newParser(Reader reader, JsonParserFactory factory) {
        return new JakartaParser(factory.createParser(reader));
    }

    @Override
    public Features features() {
        return JakartaAdapter.FEATURES;
    }

    /**
     * {@inheritDoc}
     * <p>
     * Advances the underlying Jakarta JSON parser to the next token and translates
     * it into a tree processing event.
     * </p>
     * <p>
     * Updates the current node type and traversal context according to the
     * encountered token. Returns {@code null} when the end of the input is reached.
     * </p>
     *
     * @throws IllegalStateException if the encountered token is inconsistent with
     *                               the current traversal context
     */
    @Override
    public Event next() {

        if (!parser.hasNext()) {
            nodeType = null;
            context = contexts.peek();
            return null;
        }

        context = contexts.peek();

        if (NodeContext.FIRST_ELEMENT == context) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }

        return switch (parser.next()) {
        case START_OBJECT -> {
            contexts.push(NodeContext.FIRST_ENTRY_KEY);
            nodeType = NodeType.MAP;
            yield Event.BEGIN_MAP;
        }
        case END_OBJECT -> {
            contexts.pop();
            this.context = contexts.peek();
            nodeType = NodeType.MAP;
            yield Event.END_MAP;
        }
        case START_ARRAY -> {
            contexts.push(NodeContext.FIRST_ELEMENT);
            nodeType = NodeType.SEQUENCE;
            yield Event.BEGIN_SEQUENCE;
        }
        case END_ARRAY -> {
            contexts.pop();
            this.context = contexts.peek();
            nodeType = NodeType.SEQUENCE;
            yield Event.END_SEQUENCE;
        }
        case VALUE_NULL -> {
            nodeType = NodeType.NULL;
            yield Event.SCALAR;
        }
        case VALUE_TRUE -> {
            nodeType = NodeType.TRUE;
            yield Event.SCALAR;
        }
        case VALUE_FALSE -> {
            nodeType = NodeType.FALSE;
            yield Event.SCALAR;
        }
        case VALUE_NUMBER -> {
            nodeType = NodeType.NUMBER;
            yield Event.SCALAR;
        }
        case KEY_NAME -> {
            if (NodeContext.FIRST_ENTRY_KEY == contexts.peek()) {
                contexts.pop();
                contexts.push(NodeContext.ENTRY_VALUE);
            } else if (NodeContext.ENTRY_VALUE == context) {
                context = NodeContext.ENTRY_KEY;
            } else {
                throw new IllegalStateException();
            }
            nodeType = NodeType.STRING;
            yield Event.SCALAR;
        }
        case VALUE_STRING -> {
            nodeType = NodeType.STRING;
            yield Event.SCALAR;
        }
        };

    }

    /**
     * {@inheritDoc}
     * <p>
     * Returns integral values as {@link Long} when they fit within the {@code long}
     * range, or as {@link java.math.BigInteger} otherwise. Non-integral values are
     * returned as {@link BigDecimal}.
     * </p>
     */
    @Override
    public Number numberValue() {
        final BigDecimal number = parser.getBigDecimal();
        if (parser.isIntegralNumber()) {
            // getLong() wraps around values out of the long range, as
            // BigDecimal#longValue() does
            return number.compareTo(LONG_MIN) >= 0 && number.compareTo(LONG_MAX) <= 0
                    ? (Number) number.longValue()
                    : number.toBigInteger();
        }
        return number;
    }

    /**
     * {@inheritDoc}
     *
     * @return the current JSON string value
     */
    @Override
    public String stringValue() {
        return parser.getString();
    }

    /**
     * {@inheritDoc}
     *
     * @throws UnsupportedOperationException always, as binary values are not
     *                                       supported by this parser
     */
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
        return JakartaParser.class.getSimpleName() + "[context=" + context + ", type=" + nodeType + "]";
    }

    /**
     * Closes the underlying Jakarta JSON parser.
     *
     * @throws IOException if an I/O error occurs while closing the parser
     */
    @Override
    public void close() throws IOException {
        parser.close();
    }
}
