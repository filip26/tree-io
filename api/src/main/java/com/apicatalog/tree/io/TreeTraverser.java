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
import java.util.Iterator;

import com.apicatalog.tree.io.Tree.Event;
import com.apicatalog.tree.io.Tree.EventConsumer;
import com.apicatalog.tree.io.Tree.NodeType;

/**
 * Facilitates stateful traversal of a hierarchical tree structure.
 * <p>
 * The traverser maintains a current position within the tree. Accessor methods
 * (e.g., {@link #stringValue()}, {@link #numberValue()}) are state-dependent
 * and must only be invoked when the traverser is positioned on a compatible
 * {@link NodeType}.
 * </p>
 *
 * @param <T> the type of the tree structure being traversed
 */
public interface TreeTraverser<T> extends TreeCursor, Iterator<Event> {

    /**
     * Initiates a traversal of the tree structure, forwarding each event to the
     * specified consumer. Traversal stops when the consumer rejects an event or no
     * further events are available.
     *
     * @param consumer the visitor logic invoked for each node, receiving the
     *                 current event type and the traverser instance
     * @return {@code true} if traversal completes; {@code false} if the consumer
     *         stops traversal
     * @throws UncheckedIOException if an I/O error occurs during traversal.
     */
    default boolean traverse(EventConsumer consumer) {
        while (hasNext()) {
            if (!consumer.accept(next(), this)) {
                return false;
            }
        }
        return true;
    }

    /**
     * Advances the cursor to the next token in the stream and returns its type.
     *
     * @return the next structural or scalar {@link Event} in the sequence, or null
     *         if the end of the input has been reached.
     */
    @Override
    Event next();
}