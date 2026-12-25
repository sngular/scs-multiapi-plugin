package com.sngular.scsplugin.testreferenceallof.consumer;

import java.util.function.Consumer;

import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import com.sngular.scsplugin.testreferenceallof.model.SomeMessage;

@Configuration
public class Subscriber {

  private final IReceiveSomeMessage receiveSomeMessage;

  protected Subscriber(final IReceiveSomeMessage receiveSomeMessage) {
    this.receiveSomeMessage = receiveSomeMessage;
  }

  @Bean
  public Consumer<SomeMessage> receiveSomeMessage() {
    return value -> receiveSomeMessage.receiveSomeMessage(value);
  }


}
