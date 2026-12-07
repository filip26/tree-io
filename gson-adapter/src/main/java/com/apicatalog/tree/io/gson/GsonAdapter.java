package com.apicatalog.tree.io.gson;

import java.util.Set;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeType;
import com.google.gson.Gson;

class GsonAdapter {

    /**
     * A Gson instance with default settings, shared as it is immutable and
     * thread-safe.
     */
    static final Gson DEFAULT_GSON = new Gson();

    static final Features FEATURES = new Features(
            // keys
            Set.of(NodeType.STRING),
            // nodes
            Set.of(
                    NodeType.SEQUENCE,
                    NodeType.MAP,
                    NodeType.NUMBER,
                    NodeType.STRING,
                    NodeType.FALSE,
                    NodeType.TRUE,
                    NodeType.NULL));
}
