import 'package:fast_immutable_collections/fast_immutable_collections.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';

typedef CollectionMap = IMap<Ir, Ir>;
typedef CollectionSet = ISet<Ir>;

Ir wrapMap(CollectionMap value) => IrNativeValue(hostValue(value));
Ir wrapSet(CollectionSet value) => IrNativeValue(hostValue(value));

Eval<Ir> withMap(Ir ir, Eval<Ir> Function(CollectionMap) f) =>
    switch (to<CollectionMap>(ir)) {
      final CollectionMap value => f(value),
      null => invalid(['map']),
    };

Eval<Ir> withSet(Ir ir, Eval<Ir> Function(CollectionSet) f) =>
    switch (to<CollectionSet>(ir)) {
      final CollectionSet value => f(value),
      null => invalid(['set']),
    };

Eval<Ir> withSetOrVoid(Ir ir, Eval<Ir> Function(CollectionSet) f) =>
    ir is IrVoid ? f(CollectionSet()) : withSet(ir, f);

Eval<Ir> shared(
  Ir ir,
  Eval<Ir> Function(CollectionMap) fm,
  Eval<Ir> Function(CollectionSet) fs,
) => switch (to<CollectionMap>(ir)) {
  final CollectionMap value => fm(value),
  null => switch (to<CollectionSet>(ir)) {
    final CollectionSet value => fs(value),
    null => invalid(['map or set']),
  },
};

Eval<Ir> invalid(List<String> expected) =>
    throwError(wrongArgumentType(expected));
