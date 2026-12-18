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
