package com.sngular.scsplugin.withoutids.model.event.consumer;

import java.util.function.Consumer;

import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import com.sngular.scsplugin.withoutids.model.event.CreateOrderMessageDTO;
import com.sngular.scsplugin.withoutids.model.event.OrderDTO;

@Configuration
public class TestClassName {

  private final ISubscribeOperation subscribeOperation;

  private final IAuditOperation auditOperation;

  protected TestClassName(final ISubscribeOperation subscribeOperation, final IAuditOperation auditOperation) {
    this.subscribeOperation = subscribeOperation;
    this.auditOperation = auditOperation;
  }

  @Bean
  public Consumer<CreateOrderMessageDTO> subscribeOperation() {
    return value -> subscribeOperation.subscribeOperation(value);
  }

  @Bean
  public Consumer<OrderDTO> auditOperation() {
    return value -> auditOperation.auditOperation(value);
  }


}
