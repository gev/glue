import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir contains = IrNativeFunc(containsImpl);

Eval<Ir> containsImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(containsWith(collection)));

Eval<Ir> Function(Ir) containsWith(Ir collection) =>
    (Ir key) => shared(
      collection,
      (m) => Eval.pure(IrBool(m.containsKey(key))),
      (s) => Eval.pure(IrBool(s.contains(key))),
    );
