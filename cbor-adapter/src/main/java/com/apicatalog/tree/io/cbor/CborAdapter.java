package com.apicatalog.tree.io.cbor;

import java.util.Set;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeType;

class CborAdapter {

    static final Features FEATURES = new Features(
            // keys
            Set.of(
                    NodeType.SEQUENCE,
                    NodeType.MAP,
                    NodeType.NUMBER,
                    NodeType.STRING,
                    NodeType.BINARY),
            // nodes
            Set.of(
                    NodeType.SEQUENCE,
                    NodeType.MAP,
                    NodeType.NUMBER,
                    NodeType.STRING,
                    NodeType.BINARY,
                    NodeType.FALSE,
                    NodeType.TRUE,
                    NodeType.NULL));

    // RFC 8949: tag 2 (unsigned bignum)
    static final int TAG_2 = 0xC2;
    // RFC 8949: tag 3 (negative bignum)
    static final int TAG_3 = 0xC3;
    // RFC 8949: tag 4 (big decimal)
    static final int TAG_4 = 0xC4;

    static final int IEEE_754_HALF_PRECISION_FLOAT = 0xF9;
    static final int IEEE_754_SINGLE_PRECISION_FLOAT = 0xFA;
    static final int IEEE_754_DOUBLE_PRECISION_FLOAT = 0xFB;
}
