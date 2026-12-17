package com.apicatalog.tree.io;

import com.apicatalog.tree.io.Tree.Features;

/**
 * Provides information about the capabilities supported by a tree processor.
 */
public interface TreeProcessor {

    /**
     * Returns the features supported by this processor.
     *
     * @return the supported tree features
     */
    Features features();
}
