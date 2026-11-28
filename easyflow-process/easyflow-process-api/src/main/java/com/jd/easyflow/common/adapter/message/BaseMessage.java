package com.jd.easyflow.common.adapter.message;

import java.io.Serializable;
import java.util.Map;

/**
 * @author liyuliang5
 *
 */
public class BaseMessage implements Serializable {

    private static final long serialVersionUID = 1L;

    private Map<String, Object> ext;

    public Map<String, Object> getExt() {
        return ext;
    }

    public void setExt(Map<String, Object> ext) {
        this.ext = ext;
    }
}
