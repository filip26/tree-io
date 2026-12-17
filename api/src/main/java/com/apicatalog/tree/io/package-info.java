/**
 * Provides common abstractions for reading, traversing, composing, and emitting
 * tree structures through event-based processing.
 *
 * <p>
 * The package separates tree processing from concrete tree representations.
 * {@link com.apicatalog.tree.io.TreeParser} and
 * {@link com.apicatalog.tree.io.TreeTraverser} expose tree data as events,
 * while {@link com.apicatalog.tree.io.TreeEmitter} provides a uniform
 * abstraction for consuming those events.
 * </p>
 *
 * <p>
 * {@link com.apicatalog.tree.io.TreeComposer} specializes event emission by
 * producing an in-memory tree representation.
 * {@link com.apicatalog.tree.io.TreeCursor} provides access to the current
 * node's value, type, and structural context.
 * </p>
 *
 * <p>
 * {@link com.apicatalog.tree.io.TreeProcessor} exposes the capabilities
 * supported by a tree processor through its feature descriptor.
 * </p>
 *
 * @see com.apicatalog.tree.io.Tree
 * @see com.apicatalog.tree.io.TreeParser
 * @see com.apicatalog.tree.io.TreeTraverser
 * @see com.apicatalog.tree.io.TreeEmitter
 * @see com.apicatalog.tree.io.TreeComposer
 * @see com.apicatalog.tree.io.TreeCursor
 * @see com.apicatalog.tree.io.TreeProcessor
 */
package com.apicatalog.tree.io;