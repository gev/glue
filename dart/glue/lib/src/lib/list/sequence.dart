import 'package:glue/src/ir.dart';

List<IrString> characters(String text) => [
  for (final rune in text.runes) IrString(String.fromCharCode(rune)),
];

Ir asList(Ir value) =>
    value is IrString ? IrList(characters(value.value)) : value;
