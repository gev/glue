import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/sequence.dart';

/// Last function - returns the last element of a list
/// Mirrors Haskell Glue.Lib.List.Last.last exactly
Ir last = IrNativeFunc(lastImpl);

/// Last function implementation
/// Mirrors Haskell Glue.Lib.List.Last.lastImpl exactly
Eval<Ir> lastImpl(Ir arg) {
  return switch (asList(arg)) {
    IrVoid() => Eval.pure(IrVoid()),
    IrList(elements: final elements) =>
      elements.isNotEmpty ? Eval.pure(elements.last) : Eval.pure(IrVoid()),
    _ => throwError(wrongArgumentType(['list'])),
  };
}
