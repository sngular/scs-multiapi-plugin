package com.sngular.multifileplugin.testsimplebuild.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import javax.validation.Valid;
import lombok.Builder;
import lombok.Value;
import lombok.extern.jackson.Jacksonized;

@Value
public class PolicyClaimDTO {

  @JsonProperty(value ="proofOfDeliveryDocument")
  @Valid
  private DocumentDTO proofOfDeliveryDocument;

  @JsonProperty(value ="invoiceDocument")
  @Valid
  private DocumentDTO invoiceDocument;

  @JsonProperty(value ="claimKind")
  private String claimKind;

  @JsonProperty(value ="merchantContactDetails")
  @Valid
  private ContactDTO merchantContactDetails;

  @JsonProperty(value ="claimDocument")
  @Valid
  private DocumentDTO claimDocument;

  @JsonProperty(value ="debtorContactDetails")
  @Valid
  private ContactDTO debtorContactDetails;


  @Builder
  @Jacksonized
  private PolicyClaimDTO(DocumentDTO proofOfDeliveryDocument, DocumentDTO invoiceDocument, String claimKind, ContactDTO merchantContactDetails, DocumentDTO claimDocument, ContactDTO debtorContactDetails) {
    this.proofOfDeliveryDocument = proofOfDeliveryDocument;
    this.invoiceDocument = invoiceDocument;
    this.claimKind = claimKind;
    this.merchantContactDetails = merchantContactDetails;
    this.claimDocument = claimDocument;
    this.debtorContactDetails = debtorContactDetails;

  }

}
