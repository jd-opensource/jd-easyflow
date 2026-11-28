package com.jd.easyflow.admin.form.adapter.page;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.springframework.stereotype.Controller;
import org.springframework.ui.Model;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.ResponseBody;
import org.springframework.web.context.request.NativeWebRequest;

import com.jd.easyflow.admin.form.adapter.page.converter.PagerConverter;
import com.jd.easyflow.common.adapter.export.dto.ExportRequest;
import com.jd.easyflow.common.adapter.export.dto.ExportResponse;
import com.jd.easyflow.common.adapter.export.dto.pager.PagerResult;
import com.jd.easyflow.common.adapter.export.util.ExportResponseUtil;
import com.jd.easyflow.common.adapter.page.BasePageController;
import com.jd.easyflow.common.dto.DataResponse;
import com.jd.easyflow.common.dto.pager.PagerCondition;
import com.jd.easyflow.form.adapter.export.FormTemplateExport;
import com.jd.easyflow.form.adapter.export.dto.FormTemplateDTO;
import com.jd.easyflow.objects.factory.ObjectFactorys;

/**
 *
 * @author liyuliang5
 *
 */
@Controller
public class FormTemplateAdminController extends BasePageController {

    private FormTemplateExport formTemplateExport;

    @RequestMapping("easyflow/formTemplate/formTemplateList")
    public String templateList(Model model) {
        return "easyflow/formtemplate/formTemplateList";
    }

    @RequestMapping("easyflow/formTemplate/ajax/getListData")
    @ResponseBody
    public DataResponse<PagerResult> getData(NativeWebRequest request) {
        PagerCondition condition = getPagerCondition(request);
        checkPageParams(condition);
        ExportResponse<PagerResult> response = getFormTemplateExport()
                .find(new ExportRequest(PagerConverter.INSTANCE.convert(condition)));
        PagerResult pagerResult = ExportResponseUtil.unwrap(response);
        List list = pagerResult == null ? null : pagerResult.getList();
        if (list != null) {
            // Config may be a large JSON, do not send it to the list page.
            list.forEach(o -> ((FormTemplateDTO) o).setConfig(null));
        }
        return new DataResponse<>(pagerResult);
    }

    @RequestMapping("easyflow/formTemplate/formTemplateDetail")
    public String detailPage(String templateCode, Model model) {
        ExportResponse<FormTemplateDTO> response = getFormTemplateExport().get(new ExportRequest(templateCode));
        FormTemplateDTO formTemplate = ExportResponseUtil.unwrap(response);
        model.addAttribute("detail", formTemplate);
        return "easyflow/formtemplate/formTemplateDetail";
    }

    @RequestMapping("easyflow/formTemplate/formTemplateAdd")
    public String addPage(Model model) {
        return "easyflow/formtemplate/formTemplateAdd";
    }

    @RequestMapping("easyflow/formTemplate/formTemplateEdit")
    public String editPage(String templateCode, Model model) {
        ExportResponse<FormTemplateDTO> response = getFormTemplateExport().get(new ExportRequest(templateCode));
        model.addAttribute("detail", ExportResponseUtil.unwrap(response));
        return "easyflow/formtemplate/formTemplateEdit";
    }

    @RequestMapping("easyflow/formTemplate/ajax/add")
    @ResponseBody
    public DataResponse<Void> add(FormTemplateDTO formTemplate) {
        ExportResponse<Void> response = getFormTemplateExport().add(new ExportRequest(formTemplate));
        return buildResult(response);
    }

    @RequestMapping("easyflow/formTemplate/ajax/edit")
    @ResponseBody
    public DataResponse<Void> edit(FormTemplateDTO formTemplate) {
        ExportResponse<Void> response = getFormTemplateExport().update(new ExportRequest(formTemplate));
        return buildResult(response);
    }

    @RequestMapping("easyflow/formTemplate/ajax/getTemplate")
    @ResponseBody
    public DataResponse<Map<String, Object>> getTemplate(String templateCode) {
        ExportResponse<FormTemplateDTO> response = getFormTemplateExport().get(new ExportRequest(templateCode));
        FormTemplateDTO formTemplate = ExportResponseUtil.unwrap(response);
        Map<String, Object> result = new HashMap<>();
        result.put("config", formTemplate == null ? null : formTemplate.getConfig());
        return new DataResponse<>(result);
    }

    /**
     * Convert an export response to a page response, so that a failed operation is
     * reported to the front end instead of always returning success.
     */
    private DataResponse<Void> buildResult(ExportResponse<Void> response) {
        DataResponse<Void> result = new DataResponse<>();
        if (response == null || !response.isSuccess()) {
            result.setResultCode(response == null ? null : response.getResCode());
            result.setResultMsg(response == null ? null : response.getResDesc());
        }
        return result;
    }

    public FormTemplateExport getFormTemplateExport() {
        if (formTemplateExport == null) {
            formTemplateExport = ObjectFactorys.getDefault().getObject(FormTemplateExport.class);
        }
        return formTemplateExport;
    }

}
