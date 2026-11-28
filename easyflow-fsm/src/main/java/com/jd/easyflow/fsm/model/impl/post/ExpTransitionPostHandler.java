package com.jd.easyflow.fsm.model.impl.post;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.jd.easyflow.fsm.FsmContext;
import com.jd.easyflow.fsm.model.PostHandleResult;
import com.jd.easyflow.fsm.model.TransitionContext;

/**
 * 
 * @author liyuliang5
 *
 */
public class ExpTransitionPostHandler extends AbstractTransitionPostHandler {

	private static final Logger logger = LoggerFactory.getLogger(ExpTransitionPostHandler.class);

	private String exp;

	public ExpTransitionPostHandler() {
	}

	public ExpTransitionPostHandler(String exp) {
		this.exp = exp;
	}

	@Override
	public PostHandleResult postHandle(TransitionContext transitionContext, FsmContext context) {
	    if (context.isLogOn() && logger.isInfoEnabled()) {
	        logger.info("EVAL SPEL:" + exp);
	    }
		Object result = context.getElEvaluator().eval(exp, transitionContext, context, null);
		if (context.isLogOn() && logger.isInfoEnabled()) {
		    logger.info("SPEL RESULT:" + result);
		}
		if (result == null) {
		    return null;
		}
		// Expression may return PostHandleResult directly, then use it as the final result.
		if (result instanceof PostHandleResult) {
		    return (PostHandleResult) result;
		}
		// Otherwise the result should be the post state ID, otherwise ClassCastException is expected.
		return new PostHandleResult((String) result);
	}

	public String getExp() {
		return exp;
	}

	public void setExp(String exp) {
		this.exp = exp;
	}

}
