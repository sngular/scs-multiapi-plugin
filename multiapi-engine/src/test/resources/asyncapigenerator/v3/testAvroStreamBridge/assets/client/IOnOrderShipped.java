package com.sngular.scsplugin.avrostreambridge.client.events;

import com.sngular.scsplugin.avrostreambridge.events.OrderShipped;
import com.sngular.scsplugin.avrostreambridge.client.events.MessageWrapper;

public interface IOnOrderShipped {

  void onOrderShipped(final MessageWrapper<OrderShipped, String> value);
}