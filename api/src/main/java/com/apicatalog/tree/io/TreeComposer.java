package com.apicatalog.tree.io;

/**
 * Builds an in-memory tree representation by accepting tree events.
 *
 * @param <T> the type of the composed tree
 */
public interface TreeComposer<T> extends TreeEmitter {

    /**
     * Returns the in-memory tree built from the accepted events.
     *
     * @return the composed tree
     */
    T compose();
}
