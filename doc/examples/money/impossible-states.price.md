# A price which keeps its tax apart

The seller, the buyer and the tax authority see three different numbers in one price, and each
is a valid amount of money. A `Price` holds the principal and the tax separately, so either is
exact, and is shown as the amount the buyer pays. Prices add principal to principal and tax to
tax, and only in one currency.

```scala fuel
compile
frame
  label Prices in two currencies, added
  errors show
  code
      import currencies.{Gbp, Eur}, currencyStyles.localCurrencyStyle

      val basket = Gbp(2.30).tax(0.2) + Eur(1.00).tax(0.2)
      val label: Text = basket.show
frame
  label Prices in one currency, added and shown
  highlight show  the amount the buyer pays, tax included
  code
      import currencies.Gbp, currencyStyles.localCurrencyStyle

      val basket = Gbp(2.30).tax(0.2) + Gbp(1.00).tax(0.2)
      val label: Text = basket.show
##
```

```scala fuel
run
##
import stdios.javaLangSystemStdio, termcapDefinitions.xterm256Termcap

Out.println(basket.principal.show)
Out.println(basket.tax.show)
Out.println(label)
```

[Prices and tax](../../soundness/modules/money.md#prices-and-tax) describes the rounding.
