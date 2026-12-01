package com.sngular.scsplugin.withoutids.model.event.consumer;

import com.sngular.scsplugin.withoutids.model.event.OrderDTO;

public interface IAuditOperation {

  void auditOperation(final OrderDTO value);
}