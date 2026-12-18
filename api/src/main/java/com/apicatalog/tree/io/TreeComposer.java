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
