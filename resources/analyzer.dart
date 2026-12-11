// Analyzer helper for SDKs >= 3.14, using package:analyzer 14.7.0.
// Keep analyzer_legacy_dart3.dart and analyzer_legacy_dart2.dart for older SDKs.
import 'dart:io';
import 'dart:convert';
import 'dart:async';
import 'package:analyzer/dart/analysis/analysis_context_collection.dart';
import 'package:analyzer/dart/analysis/results.dart';
import 'package:analyzer/file_system/physical_file_system.dart';
import 'package:analyzer/file_system/overlay_file_system.dart';
import 'package:analyzer/dart/element/visitor2.dart';
import 'package:analyzer/dart/element/element.dart';
import 'package:analyzer/dart/element/type.dart';
import 'package:analyzer/dart/element/nullability_suffix.dart';
import 'package:path/path.dart';

bool isPublic(Element e) => e.isPublic;

R fnil<R, E>(R f(E e), E? x, R fallback) => x != null ? f(x) : fallback;

String M(Map<String, dynamic> m) {
  final sb = StringBuffer("{");
  var first = true;
  m.forEach((k, v) {
    if (v == null || v == false || v is Iterable && v.isEmpty) return;
    if (first)
      first = false;
    else
      sb.write("\n");
    sb
      ..write(k)
      ..write(" ");
    if (v is Iterable) {
      sb.write("[");
      v.forEach((e) => sb
        ..write(M(e))
        ..write(" "));
      sb.write("]");
      return;
    }
    if (v is Map) {
      sb.write(M(v.cast<String, dynamic>()));
      return;
    }
    sb.write(v);
  });
  sb.write("}");
  return sb.toString();
}

Map<String, dynamic> emitType(LibraryElement rootLib, DartType t) {
  final lib = t.element?.library?.uri.toString();

  if (t is RecordType) {
    return {
      ':element-name': "\"Record\"",
      ":kind": ":record",
      ":qname": "dc.Record",
      ":canon-qname": "dc.Record",
      ":canon-lib": "\"dart:core\"",
      ":lib": "\"dart:core\"",
      ':nullable': t.isDartCoreNull ||
          t.nullabilitySuffix == NullabilitySuffix.question,
      ':positional-fields': t.positionalFields
          .map((e) => {':type': emitType(rootLib, e.type)}),
      ':named-fields': t.namedFields
          .map((e) => {':type': emitType(rootLib, e.type), ':name': e.name})
    };
  }
  if (t is FunctionType) {
    return {
      ':element-name': "\"Function\"",
      ":kind": ":function",
      ":qname": "dc.Function",
      ":canon-qname": "dc.Function",
      ":canon-lib": "\"dart:core\"",
      ":lib": "\"dart:core\"",
      ':nullable': t.isDartCoreNull ||
          t.nullabilitySuffix == NullabilitySuffix.question,
      ':return-type': emitType(rootLib, t.returnType),
      ':parameters':
          t.formalParameters.map((e) => emitParameter(rootLib, e)),
      ':type-parameters':
          t.typeParameters.map((e) => emitTypeParameter(rootLib, e))
    };
  }
  if (t is DynamicType) {
    return {
      ":kind": ":class",
      ":qname": "dc.dynamic",
      ":canon-qname": "dc.dynamic",
      ":canon-lib": "\"dart:core\"",
      ":lib": "\"dart:core\"",
      ":element-name": "\"dynamic\"",
      ":type-parameters": []
    };
  }
  if (t is VoidType) {
    return {
      ":kind": ":class",
      ":qname": "void",
      ":canon-qname": "void",
      ":element-name": "\"void\""
    };
  }
  if (t is NeverType) {
    return {
      ":kind": ":class",
      ":qname": "dc.Never",
      ":canon-qname": "dc.Never",
      ":canon-lib": "\"dart:core\"",
      ":lib": "\"dart:core\"",
      ":element-name": "\"Never\""
    };
  }
  if (t is TypeParameterType) {
    var res = emitTypeArgument(rootLib, t.element);
    res[":nullable"] =
        t.isDartCoreNull || t.nullabilitySuffix == NullabilitySuffix.question;
    return res;
  }
  // Use the declaration name, not a pretty-printed type containing arguments
  // or nullability suffixes.
  final name = t.element?.name ?? t.getDisplayString();
  assert(!name.contains('<'), 'Unexpected type name containing "<": $name');
  final canonLib = lib == null ? null : "\"${lib}\"";
  var exportingLib = canonLib;
  if (canonLib != null && t.element != null) {
    final exported = rootLib.exportNamespace.get2(t.element!.displayName);
    if (exported != null && exported.id == t.element!.id) {
      exportingLib = "\"${rootLib.uri}\"";
    }
  }
  return {
    ':kind': ':class',
    ':element-name': "\"${name}\"",
    ':nullable':
        t.isDartCoreNull || t.nullabilitySuffix == NullabilitySuffix.question,
    ':canon-lib': canonLib,
    ':lib': exportingLib,
    ':canon-qname-placeholder': canonLib == null ? null : true,
    ':type-parameters': t is ParameterizedType
        ? t.typeArguments.map((e) => emitType(rootLib, e))
        : null
  };
}

Map<String, dynamic> emitTypeParameter(
    LibraryElement rootLib, TypeParameterElement tp) {
  var f = (t) => emitType(rootLib, t);
  return {
    ":kind": ":class",
    ":element-name": "\"${tp.displayName}\"",
    ":qname": "${tp.displayName}",
    ":canon-qname": "${tp.displayName}",
    ":is-param": true,
    ":bound": fnil(f, tp.bound, null)
  };
}

Map<String, dynamic> emitTypeArgument(
    LibraryElement rootLib, TypeParameterElement tp) {
  return {
    ":kind": ":class",
    ":element-name": "\"${tp.displayName}\"",
    ":qname": "${tp.displayName}",
    ":canon-qname": "${tp.displayName}",
    ":is-param": true
  };
}

Map<String, dynamic> emitParameter(
    LibraryElement rootLib, FormalParameterElement p) {
  // name is the public call-site name, e.g. repaint for this._repaint.
  final name = p.name ?? '';
  return {
    ":name": name.isEmpty ? null : name,
    ":kind": p.isNamed ? ':named' : ':positional',
    ':type': emitType(rootLib, p.type),
    ':optional': p.isOptional
  };
}

class TopLevelVisitor extends ThrowingElementVisitor2<Map<String, dynamic>> {
  final LibraryElement rootLib;
  TopLevelVisitor(this.rootLib);

  Map<String, dynamic> _visitInterfaceElement(InterfaceElement e,
      {String? interfaceTypeAliasDisplayName}) {
    var f = (t) => emitType(rootLib, t);
    Map<String, dynamic> classData = {
      ':kind': ':class',
      ':canon-qname-placeholder': true,
      ':canon-lib': '"${e.library.uri}"',
      ':lib': '"${rootLib.uri}"',
      ':private': e.isPrivate,
      ':internal': e.metadata.hasInternal,
      ':type-parameters':
          e.typeParameters.map((e) => emitTypeParameter(rootLib, e)),
      ':super': fnil(f, e.supertype, null),
      ':mixins': e.mixins.map((e) => emitType(rootLib, e)),
      ':interfaces': e.interfaces.map((e) => emitType(rootLib, e))
    };
    if (e is MixinElement) {
      classData[':on'] =
          e.superclassConstraints.map((e) => emitType(rootLib, e));
    }
    for (final m in e.methods.where(isPublic)) {
      final name = m.displayName;
      classData[
          "\"${name == '-' && m.formalParameters.isEmpty ? 'unary-' : name}\""] = {
        ':kind': ':method',
        ':operator': m.isOperator,
        ':static': m.isStatic,
        ':return-type': emitType(rootLib, m.returnType),
        ':parameters': m.formalParameters.map((e) => emitParameter(rootLib, e)),
        ':type-parameters':
            m.typeParameters.map((e) => emitTypeParameter(rootLib, e))
      };
    }
    for (final c in e.constructors.where(isPublic)) {
      final className = interfaceTypeAliasDisplayName ?? e.displayName;
      // The new model calls unnamed constructors Class.new; the compiler's
      // existing protocol uses Class for these and Class.name for named ones.
      final name = c.name == 'new' ? className : '$className.${c.name}';
      classData["\"${name}\""] = {
        ':kind': ':constructor',
        ':named': c.name != 'new',
        ':const': c.isConst,
        ':return-type': emitType(rootLib, c.returnType),
        ':parameters': c.formalParameters.map((e) => emitParameter(rootLib, e)),
        ':type-parameters':
            c.typeParameters.map((e) => emitTypeParameter(rootLib, e))
      };
    }
    for (final field in e.fields.where(isPublic)) {
      classData["\"${field.displayName}\""] = _emitProperty(field);
    }
    return classData;
  }

  Map<String, dynamic> _emitProperty(PropertyInducingElement e) {
    return {
      ':kind': ':field',
      ':static': e.isStatic,
      ':const': e.isConst,
      ':getter': e.getter != null,
      ':setter': e.setter != null,
      ':type': emitType(rootLib, e.type),
      ':setter-type': e.setter != null
          ? emitType(rootLib, e.setter!.formalParameters.first.type)
          : null
    };
  }

  @override
  Map<String, dynamic> visitExtensionTypeElement(ExtensionTypeElement e) {
    return _visitInterfaceElement(e);
  }

  @override
  Map<String, dynamic> visitClassElement(ClassElement e) {
    return _visitInterfaceElement(e);
  }

  @override
  Map<String, dynamic> visitExtensionElement(ExtensionElement e) {
    Map<String, dynamic> classData = {
      ':kind': ':class',
      ':canon-qname-placeholder': true,
      ':canon-lib': '"${e.library.uri}"',
      ':lib': '"${rootLib.uri}"',
      ':private': e.isPrivate,
      ':internal': e.metadata.hasInternal,
      ':type-parameters':
          e.typeParameters.map((e) => emitTypeParameter(rootLib, e))
    };
    for (final m in e.methods.where(isPublic)) {
      final name = m.displayName;
      classData[
          "\"${name == '-' && m.formalParameters.isEmpty ? 'unary-' : name}\""] = {
        ':kind': ':method',
        ':operator': m.isOperator,
        ':static': m.isStatic,
        ':return-type': emitType(rootLib, m.returnType),
        ':parameters': m.formalParameters.map((e) => emitParameter(rootLib, e)),
        ':type-parameters':
            m.typeParameters.map((e) => emitTypeParameter(rootLib, e))
      };
    }
    classData["\"${e.displayName}\""] = {
      ':kind': ':constructor',
      ':return-type': emitType(rootLib, e.extendedType),
      ':parameters': [
        {
          ":name": "ext",
          ":kind": ':positional',
          ':type': emitType(rootLib, e.extendedType)
        }
      ],
      ':type-parameters':
          e.typeParameters.map((e) => emitTypeParameter(rootLib, e))
    };
    for (final field in e.fields.where(isPublic)) {
      classData["\"${field.displayName}\""] = _emitProperty(field);
    }
    return classData;
  }

  Map<String, dynamic> _visitProperty(PropertyInducingElement e) {
    return {
      ..._emitProperty(e),
      ':canon-qname-placeholder': true,
      ':canon-lib': '"${e.library.uri}"',
      ':lib': '"${rootLib.uri}"'
    };
  }

  @override
  Map<String, dynamic> visitGetterElement(GetterElement e) {
    return _visitProperty(e.variable);
  }

  @override
  Map<String, dynamic> visitSetterElement(SetterElement e) {
    return _visitProperty(e.variable);
  }

  @override
  Map<String, dynamic> visitTopLevelVariableElement(TopLevelVariableElement e) {
    return _visitProperty(e);
  }

  @override
  Map<String, dynamic> visitMixinElement(MixinElement e) {
    return _visitInterfaceElement(e);
  }

  @override
  Map<String, dynamic> visitEnumElement(EnumElement e) {
    return _visitInterfaceElement(e);
  }

  @override
  Map<String, dynamic> visitTypeAliasElement(TypeAliasElement e) {
    if (e.aliasedType is InterfaceType) {
      return _visitInterfaceElement(
          e.aliasedType.element as InterfaceElement,
          interfaceTypeAliasDisplayName: e.displayName);
    }
    throw "TypeAliasElement type not handled, please contact cljd team @dupuchba or @cgrand";
  }

  @override
  Map<String, dynamic> visitTopLevelFunctionElement(TopLevelFunctionElement e) {
    return {
      ':kind': ':function',
      ':canon-qname-placeholder': true,
      ':canon-lib': '"${e.library.uri}"',
      ':lib': '"${rootLib.uri}"',
      ':parameters': e.formalParameters.map((e) => emitParameter(rootLib, e)),
      ':return-type': emitType(rootLib, e.returnType),
      ':type-parameters':
          e.typeParameters.map((e) => emitTypeParameter(rootLib, e))
    };
  }
}

late String projectDirectoryPath;

void main(List<String> args) async {
  final dir = args.isEmpty ? Directory.current : Directory(args.first);
  projectDirectoryPath =
      normalize(dir.absolute.uri.toFilePath(windows: Platform.isWindows));
  print("{:dart \"" +
      Platform.version.replaceAll("\\", "\\\\").replaceAll("\"", "\\\"") +
      "\"}");

  final resourceProvider =
      OverlayResourceProvider(PhysicalResourceProvider.INSTANCE);
  final coll = AnalysisContextCollection(
      includedPaths: [projectDirectoryPath],
      resourceProvider: resourceProvider,
      sdkPath: dirname(dirname(Platform.resolvedExecutable)));
  try {
    await doesLibraryExist(resourceProvider, coll, "dart:core");
    await doesLibraryExist(resourceProvider, coll, "dart:async");
    await for (final line
        in stdin.transform(utf8.decoder).transform(const LineSplitter())) {
      final tokens = line.split(" ");
      switch (tokens[0]) {
        case "lib":
          final exists =
              await doesLibraryExist(resourceProvider, coll, tokens[1]);
          print(exists ? true : "nil");
          break;
        case "elt":
          final elem = await retrieveElement(
              resourceProvider, coll, tokens[1], tokens[2]);
          print(elem == null ? "nil" : M(elem));
          break;
      }
    }
  } finally {
    await coll.dispose();
  }
}

Future<Map<String, dynamic>?> retrieveElement(
    OverlayResourceProvider resourceProvider,
    AnalysisContextCollection coll,
    String lib,
    String element,
    [bool reload = true]) async {
  final pathContext = resourceProvider.pathContext;
  final filePath = join(projectDirectoryPath, 'lib', 'cljdfuzzysearch.dart');
  resourceProvider.setOverlay(filePath,
      content: "import '${lib}' as libalias;\n",
      modificationStamp: DateTime.now().millisecondsSinceEpoch);
  final context = coll.contextFor(filePath);
  context.changeFile(filePath);
  await context.applyPendingFileChanges();
  final result = await context.currentSession
      .getLibraryByUri(pathContext.toUri(filePath).toString());
  if (result is LibraryElementResult) {
    final rootLib = result.element.firstFragment.libraryImports
        .firstWhere((import) => import.prefix?.name == 'libalias')
        .importedLibrary;
    if (rootLib == null) return null;
    final libraryPath = pathContext.normalize(rootLib.firstFragment.source.fullName);
    if (reload && isWithin(projectDirectoryPath, libraryPath)) {
      rootLib.session.analysisContext.changeFile(libraryPath);
      await rootLib.session.analysisContext.applyPendingFileChanges();
      final res =
          await retrieveElement(resourceProvider, coll, lib, element, false);
      if (res != null) res[":local-lib"] = true;
      return res;
    }
    var e = rootLib.exportNamespace.get2(element);
    // Private supertypes may expose inherited public members.
    e ??= rootLib.getClass(element);
    if (e == null && rootLib.children.any((e) => e.displayName == element)) {
      e = rootLib.children.firstWhere((e) => e.displayName == element);
    }
    if (e != null) {
      final res = e.accept(TopLevelVisitor(rootLib));
      if (res != null) {
        res[":element-name"] = "\"${element}\"";
        res[":toplevel"] = true;
        res[":canon-qname-placeholder"] = true;
        return res;
      }
    }
  }
  return null;
}

Future<bool> doesLibraryExist(OverlayResourceProvider resourceProvider,
    AnalysisContextCollection coll, String lib) async {
  final filePath = join(projectDirectoryPath, 'lib', 'cljdfuzzysearch.dart');
  resourceProvider.setOverlay(filePath,
      content: "import '${lib}' as fuzzyalias;\n",
      modificationStamp: DateTime.now().millisecondsSinceEpoch);
  final context = coll.contextFor(filePath);
  context.changeFile(filePath);
  await context.applyPendingFileChanges();
  final result = await context.currentSession.getErrors(filePath);
  final diagnostics = (result as ErrorsResult).diagnostics;
  return !diagnostics.any((diagnostic) =>
      diagnostic.diagnosticCode.lowerCaseName == 'uri_does_not_exist');
}
