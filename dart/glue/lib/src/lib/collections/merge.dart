import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir merge = IrNativeFunc(mergeImpl);

Eval<Ir> mergeImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(mergeWith(collection)));

Eval<Ir> Function(Ir) mergeWith(Ir collection) =>
    (Ir key) => withMap(
      collection,
      (left) => withMap(key, (right) => Eval.pure(wrapMap(left.addAll(right)))),
    );
