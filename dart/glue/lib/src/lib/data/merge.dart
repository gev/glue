import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir merge = IrNativeFunc(mergeImpl);

Eval<Ir> mergeImpl(Ir entries) => Eval.pure(IrNativeFunc(mergeWith(entries)));

Eval<Ir> Function(Ir) mergeWith(Ir entries) =>
    (Ir collection) => entries is IrVoid
    ? Eval.pure(collection)
    : collection is IrVoid
    ? Eval.pure(entries)
    : entries is IrObject && collection is IrObject
    ? Eval.pure(
        IrObject({
          ...collection.properties.unlock,
          ...entries.properties.unlock,
        }),
      )
    : withMap(
        entries,
        (incoming) => withMap(
          collection,
          (target) => Eval.pure(wrapMap(target.addAll(incoming))),
        ),
      );
