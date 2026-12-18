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

import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.Tree.NodeType;

/**
 * Represents a read-only cursor pointing to the current position within a tree
 * structure.
 * <p>
 * This interface provides a stateful view of the current traversal or parsing
 * position. Accessor methods are valid only when the cursor is positioned on a
 * node type compatible with the requested data.
 * </p>
 */
public interface TreeCursor {

    /**
     * Retrieves the numeric value at the current cursor position.
     *
     * @return the numeric value as a Number
     * @throws IllegalStateException if the current node is not a NUMBER type
     */
    Number numberValue();

    /**
     * Retrieves the string value at the current cursor position.
     *
     * @return the string value
     * @throws IllegalStateException if the current node is not a STRING type
     */
    String stringValue();

    /**
     * Retrieves the binary data at the current cursor position.
     *
     * @return a byte array containing the binary payload
     * @throws IllegalStateException if the current node is not a BINARY type
     */
    byte[] binaryValue();

    /**
     * Returns the type of the current node.
     *
     * @return the current NodeType
     */
    NodeType nodeType();

    /**
     * Returns the navigational context of the current node.
     *
     * @return the current NodeContext
     */
    NodeContext context();

    /**
     * Returns the number of entries or elements contained in the current structural
     * node.
     * <p>
     * This method is only valid when the current {@link #nodeType()} represents a
     * collection (e.g., MAP or SEQUENCE).
     * </p>
     *
     * @return the number of entries in a MAP or elements in a SEQUENCE, or
     *         {@code -1} when undefined
     * @throws IllegalStateException if the current node is not a MAP or SEQUENCE
     */
    default long dimension() {
        return -1;
    }
}