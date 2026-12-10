import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';

/// Reverse function - reverses the order of elements in a list
/// Mirrors Haskell Glue.Lib.List.Reverse.reverse exactly
Ir reverse = IrNativeFunc(reverseImpl);

/// Reverse function implementation
/// Mirrors Haskell Glue.Lib.List.Reverse.reverseImpl exactly
Eval<Ir> reverseImpl(Ir arg) {
  return switch (arg) {
    IrString(:final value) => Eval.pure(
      IrString(String.fromCharCodes(value.runes.toList().reversed)),
    ),
    IrVoid() => Eval.pure(IrVoid()),
    IrList(elements: final elements) => Eval.pure(
      IrList(elements.reversed.toList()),
    ),
    _ => throwError(wrongArgumentType(['list'])),
  };
}
