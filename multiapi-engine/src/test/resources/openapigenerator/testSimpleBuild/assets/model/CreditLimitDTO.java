package com.sngular.multifileplugin.testsimplebuild.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import javax.validation.Valid;
import lombok.Builder;
import lombok.Value;
import lombok.extern.jackson.Jacksonized;

@Value
public class CreditLimitDTO {

  @JsonProperty(value ="insuredCreditLimit")
  @Valid
  private InsuredCreditObjectDTO insuredCreditLimit;

  @JsonProperty(value ="isFundable")
  private Boolean isFundable;


  @Builder
  @Jacksonized
  private CreditLimitDTO(InsuredCreditObjectDTO insuredCreditLimit, Boolean isFundable) {
    this.insuredCreditLimit = insuredCreditLimit;
    this.isFundable = isFundable;

  }

}
