package com.sngular.scsplugin.avrostreambridge.client.events;

import java.util.function.Consumer;

import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import com.sngular.scsplugin.avrostreambridge.events.OrderShipped;
import com.sngular.scsplugin.avrostreambridge.client.events.MessageWrapper;
import org.springframework.messaging.Message;

@Configuration
public class Subscriber {

  private final IOnOrderShipped onOrderShipped;

  protected Subscriber(final IOnOrderShipped onOrderShipped) {
    this.onOrderShipped = onOrderShipped;
  }

  @Bean
  public Consumer<Message<OrderShipped>> onOrderShipped() {
    return value -> {
      final var messageWrapper = MessageWrapper.<OrderShipped, String>builder().payload(value.getPayload()).key(value.getHeaders().get("kafka_receivedMessageKey")).build();
      onOrderShipped.onOrderShipped(messageWrapper);
    };
  }


}
