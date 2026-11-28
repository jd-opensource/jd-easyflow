package com.jd.easyflow.form.domain.service;

import org.springframework.beans.factory.annotation.Autowired;

import com.jd.easyflow.common.util.AssertUtils;
import com.jd.easyflow.form.domain.model.entity.FormTemplateEntity;
import com.jd.easyflow.form.domain.repository.FormTemplateRepository;

/**
 * @author liyuliang5
 *
 */
public class FormTemplateDomainService {

    @Autowired
    FormTemplateRepository formTemplateRepository;

    public void update(FormTemplateEntity entity) {
        AssertUtils.isNotNull(entity, "form template must not be null");
        FormTemplateEntity formTemplate = formTemplateRepository.get(entity.getTemplateCode());
        AssertUtils.isNotNull(formTemplate, "form template not exists, templateCode:" + entity.getTemplateCode());
        // Keep the primary key and create time of the existing record, update in place.
        entity.setId(formTemplate.getId());
        if (entity.getCreatedDate() == null) {
            entity.setCreatedDate(formTemplate.getCreatedDate());
        }
        formTemplateRepository.update(entity);
    }

    public FormTemplateRepository getFormTemplateRepository() {
        return formTemplateRepository;
    }

    public void setFormTemplateRepository(FormTemplateRepository formTemplateRepository) {
        this.formTemplateRepository = formTemplateRepository;
    }


}
