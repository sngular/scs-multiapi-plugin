package com.sngular.scsplugin.customvalidator.model.event.customvalidator;

import java.math.BigDecimal;

import jakarta.validation.ConstraintValidator;
import jakarta.validation.ConstraintValidatorContext;

public class MultipleOfValidator implements ConstraintValidator<MultipleOf, Number> {

  private BigDecimal multiple;

  @Override
  public void initialize(final MultipleOf constraintAnnotation) {
    ConstraintValidator.super.initialize(constraintAnnotation);
    this.multiple = new BigDecimal(constraintAnnotation.multiple());
  }

  @Override
  public boolean isValid(final Number value, final ConstraintValidatorContext constraintValidatorContext) {
    // toString keeps the decimal a double prints (0.1, not 0.1000000000000000055...), and compareTo ignores scale (0.00 == 0).
    return value == null || new BigDecimal(value.toString()).remainder(multiple).compareTo(BigDecimal.ZERO) == 0;
  }
}
