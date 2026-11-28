package com.jd.easyflow.flow.model.pre;

import java.util.ArrayList;
import java.util.List;

import com.jd.easyflow.flow.model.NodeContext;
import com.jd.easyflow.flow.util.FlowConstants;

/**
 * @author liyuliang5
 */
public class NodePreHandlerHelper {


    public static void setNextNodesOfPreviousNode(List<NodeContext> previousNodes, NodeContext nodeContext) {
        if (previousNodes == null || nodeContext == null) {
            return;
        }
        for (NodeContext previous : previousNodes) {
            NodeContext[] previousNextNodes = previous.getNextNodes();
            if (previousNextNodes == null || previousNextNodes.length == 0) {
                // Previous node has no next node recorded, nothing to replace.
                continue;
            }
            if (previousNextNodes.length == 1) {
                if (! previousNextNodes[0].equals(nodeContext)) {
                    previousNextNodes[0].put(FlowConstants.NODECTX_PREVIOUS_NODES, new ArrayList<>(0));
                }
                // Always keep a mutable list here, so that later appends never fail.
                previous.put(FlowConstants.NODECTX_NEXT_NODES, newNodeContextList(nodeContext));

            } else {
                synchronized (previous) {
                    List<NodeContext> nextNodes = previous.get(FlowConstants.NODECTX_NEXT_NODES);
                    if (nextNodes == null) {
                        nextNodes = new ArrayList<NodeContext>(previousNextNodes.length);
                        for (NodeContext ctx : previousNextNodes) {
                            nextNodes.add(ctx);
                        }
                        previous.put(FlowConstants.NODECTX_NEXT_NODES, nextNodes);
                    }
                    for (int i = 0; i < nextNodes.size(); i++) {
                        NodeContext next = nextNodes.get(i);
                        if (next.getNodeId().equals(nodeContext.getNodeId()) && ! next.equals(nodeContext)) {
                            nextNodes.get(i).put(FlowConstants.NODECTX_PREVIOUS_NODES, new ArrayList<>(0));
                            nextNodes.set(i, nodeContext);
                        }
                    }
                }
            }
        }
    }

    /**
     * Build a mutable single element list, so that the value of
     * {@link FlowConstants#NODECTX_NEXT_NODES} always has the same type
     * (a mutable ArrayList) no matter which branch writes it.
     */
    private static List<NodeContext> newNodeContextList(NodeContext nodeContext) {
        List<NodeContext> nextNodes = new ArrayList<NodeContext>(1);
        nextNodes.add(nodeContext);
        return nextNodes;
    }

}
