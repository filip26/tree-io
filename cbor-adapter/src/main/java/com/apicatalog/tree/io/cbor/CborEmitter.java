package com.apicatalog.tree.io.cbor;

import java.io.Closeable;
import java.io.Flushable;
import java.io.IOException;
import java.math.BigDecimal;
import java.math.BigInteger;

import com.apicatalog.tree.io.Tree.Features;
import com.apicatalog.tree.io.Tree.NodeContext;
import com.apicatalog.tree.io.TreeEmitter;
import com.apicatalog.tree.io.TreeProcessor;

public class CborEmitter implements TreeEmitter, TreeProcessor, Flushable, Closeable {

    @Override
    public Features features() {
        return CborAdapter.FEATURES;
    }

    @Override
    public void nullValue(NodeContext context) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void booleanValue(NodeContext context, boolean value) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void stringValue(NodeContext context, String value) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void numericValue(NodeContext context, BigInteger value) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void numericValue(NodeContext context, BigDecimal value) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void binaryValue(NodeContext context, byte[] value) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void beginMap(NodeContext context) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void endMap(NodeContext context) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void beginSequence(NodeContext context) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void endSequence(NodeContext context) {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void close() throws IOException {
        // TODO Auto-generated method stub
        
    }

    @Override
    public void flush() throws IOException {
        // TODO Auto-generated method stub
        
    }
}
