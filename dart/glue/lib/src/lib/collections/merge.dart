import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir merge = IrNativeFunc(mergeImpl);

Eval<Ir> mergeImpl(Ir entries) => Eval.pure(IrNativeFunc(mergeWith(entries)));

Eval<Ir> Function(Ir) mergeWith(Ir entries) =>
    (Ir collection) => withMap(
      entries,
      (incoming) => withMap(
        collection,
        (target) => Eval.pure(wrapMap(target.addAll(incoming))),
      ),
    );
