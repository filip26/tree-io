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
package com.apicatalog.tree.io;

import java.io.UncheckedIOException;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.EventConsumer;

/**
 * Provides a uniform, performant, pull-based streaming abstraction for parsing
 * tree-like data structures. This interface decouples the process of reading a
 * tree from its underlying representation, making it suitable for both
 * deserialization and re-materialization.
 * <p>
 * The parser is forward-only and token-driven, maintaining the internal state
 * of the current position in the input stream. It emits fine-grained structural
 * and scalar tokens. The parser keeps track structural roles.
 * </p>
 */
public interface TreeParser extends TreeCursor {

    /**
     * Parses the input stream and forwards each event to the supplied consumer.
     * Parsing stops when the end of the input is reached or the consumer rejects an
     * event.
     *
     * @param consumer the consumer receiving parsed events and their cursor
     * @return {@code true} if parsing reaches the end of the input; {@code false}
     *         if the consumer stops parsing
     * @throws UncheckedIOException if an I/O error occurs during parsing.
     */
    default boolean parse(EventConsumer consumer) throws UncheckedIOException {
        var event = next();
        while (event != null) {
            if (!consumer.accept(event, this)) {
                return false;
            }
            event = next();
        }
        return true;
    }

    /**
     * Advances the cursor to the next token in the stream and returns its type.
     *
     * @return the next structural or scalar {@link Event} in the sequence, or null
     *         if the end of the input (EOF) has been reached.
     * @throws UncheckedIOException if an I/O error occurs during parsing.
     */
    Event next() throws UncheckedIOException;
}