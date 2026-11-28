package com.sngular.scsplugin.avrostreambridge.api.events;

import org.springframework.stereotype.Component;
import org.springframework.cloud.stream.function.StreamBridge;
import com.sngular.scsplugin.avrostreambridge.events.OrderCreated;
import org.springframework.messaging.support.MessageBuilder;

@Component
public class StreamBridgeProducer {

  private StreamBridge streamBridge;

  public StreamBridgeProducer(final StreamBridge streamBridge) {
    this.streamBridge = streamBridge;
  }

  public void publishOrderCreated(final OrderCreated orderCreated, final String key) {
    final var message = MessageBuilder.withPayload(orderCreated).setHeader("kafka_messageKey", key).build();
    streamBridge.send("pv.order_created.v1", message);
  }

}