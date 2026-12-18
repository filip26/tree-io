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
package com.apicatalog.tree.io.jackson;

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.util.ArrayDeque;
import java.util.Deque;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;
import com.apicatalog.tree.io.TreeParser;
import com.apicatalog.tree.io.TreeProcessor;
import com.fasterxml.jackson.core.JsonFactory;
import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonParser.NumberType;

public final class Jackson2Parser implements TreeParser, TreeProcessor, Closeable {

    private final JsonParser parser;
    private final Deque<NodeContext> contexts;

    private NodeType nodeType;
    private NodeContext context;

    private Object scalar;

    public Jackson2Parser(final JsonParser parser) {
        this(parser, new ArrayDeque<NodeContext>());
    }

    public Jackson2Parser(final JsonParser parser, final Deque<NodeContext> contexts) {
        this.parser = parser;
        this.contexts = contexts;
        this.nodeType = null;
        this.context = null;
        this.scalar = null;
        contexts.push(NodeContext.ROOT);
    }

    public static Jackson2Parser newParser(InputStream is, JsonFactory factory) throws IOException {
        return new Jackson2Parser(factory.createParser(is));
    }

    @Override
    public Features features() {
        return Jackson2Adapter.FEATURES;
    }

    @Override
    public Event next() {

        context = contexts.peek();

        if (NodeContext.FIRST_ELEMENT == context) {
            contexts.pop();
            contexts.push(NodeContext.ELEMENT);
        }
        try {
            return switch (parser.nextToken()) {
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
            case FIELD_NAME -> {
                if (NodeContext.FIRST_ENTRY_KEY == contexts.peek()) {
                    contexts.pop();
                    contexts.push(NodeContext.ENTRY_VALUE);
                } else if (NodeContext.ENTRY_VALUE == context) {
                    context = NodeContext.ENTRY_KEY;
                } else {
                    throw new IllegalStateException();
                }
                nodeType = NodeType.STRING;
                scalar = parser.getText();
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
            case VALUE_NUMBER_FLOAT, VALUE_NUMBER_INT -> {
                nodeType = NodeType.NUMBER;
                scalar = switch (parser.currentToken()) {
                case VALUE_NUMBER_FLOAT -> parser.getDecimalValue();
                case VALUE_NUMBER_INT -> parser.getNumberType() == NumberType.BIG_INTEGER
                        ? parser.getBigIntegerValue()
                        : (Number) parser.getLongValue();
                default -> throw new IllegalStateException(
                        """
                        Expected number token, but have=%s
                        """.formatted(parser.currentToken()));
                };
                yield Event.SCALAR;
            }
            case VALUE_STRING -> {
                nodeType = NodeType.STRING;
                scalar = parser.getText();
                yield Event.SCALAR;
            }
            case null -> {
                nodeType = null;
                context = contexts.peek();
                yield null;
            }
            default -> throw new IllegalStateException(
                    """
                    Unsupported token=%s
                    """.formatted(parser.currentToken()));

            };
        } catch (IOException e) {
            throw new UncheckedIOException(e);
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
        return Jackson2Parser.class.getSimpleName() + "[context=" + context + ", type=" + nodeType + "]";
    }

    @Override
    public void close() throws IOException {
        parser.close();
    }
}