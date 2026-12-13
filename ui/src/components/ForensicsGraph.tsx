import dagre from "@dagrejs/dagre";
import {
  Background,
  Controls,
  Handle,
  MarkerType,
  MiniMap,
  Position,
  ReactFlow,
  useNodesState,
  type Edge,
  type Node,
  type NodeProps,
} from "@xyflow/react";
import "@xyflow/react/dist/style.css";
import { useEffect, useMemo } from "react";
import type {
  ForensicsEdge,
  ForensicsFlag,
  ForensicsNamespaceNode,
  ForensicsNamespaceOverview,
  ForensicsNode,
} from "../api";
import css from "../views/forensics.module.css";

const DECL_W = 248;
const DECL_H = 78;
const NS_W = 236;
const NS_H = 82;

type DeclNodeData = {
  decl: ForensicsNode;
  focused: boolean;
  selected: boolean;
};

type NsNodeData = {
  ns: ForensicsNamespaceNode;
  selected: boolean;
};

function flagClass(f: ForensicsFlag): string {
  switch (f) {
    case "sorry":
    case "axiom":
    case "unsafe":
    case "native_decide":
      return css.flagCritical;
    case "alias_def":
      return css.flagWarn;
    default:
      return css.flagInfo;
  }
}

function kindClass(kind: string): string {
  if (kind === "theorem" || kind === "lemma") return css.kindTheorem;
  if (kind === "def" || kind === "abbrev") return css.kindDef;
  if (kind === "axiom") return css.kindAxiom;
  return css.kindType;
}

function DeclNode({ data }: NodeProps<Node<DeclNodeData>>) {
  const { decl, focused, selected } = data;
  const cls = [
    css.declNode,
    kindClass(decl.kind),
    focused ? css.declFocused : "",
    selected ? css.declSelected : "",
  ]
    .filter(Boolean)
    .join(" ");

  return (
    <div className={cls} data-testid={`fnode-${decl.id}`}>
      <Handle type="target" position={Position.Top} />
      <div className={css.nodeHeader}>
        <span className={css.kindPill}>{decl.kind}</span>
        <span className={css.lineNum}>L{decl.startLine}</span>
      </div>
      <div className={css.nodeTitle} title={decl.name}>
        {decl.shortName}
      </div>
      <div className={css.nodeSub} title={decl.namespace}>
        {decl.namespace}
      </div>
      {decl.flags.length > 0 && (
        <div className={css.flagRow}>
          {decl.flags.map((f) => (
            <span key={f} className={`${css.flagChip} ${flagClass(f)}`}>
              {f}
            </span>
          ))}
        </div>
      )}
      <Handle type="source" position={Position.Bottom} />
    </div>
  );
}

function NamespaceCard({ data }: NodeProps<Node<NsNodeData>>) {
  const { ns, selected } = data;
  const cls = [
    css.nsNode,
    ns.flaggedCount > 0 ? css.nsFlagged : "",
    selected ? css.declSelected : "",
  ]
    .filter(Boolean)
    .join(" ");

  return (
    <div className={cls} data-testid={`nsnode-${ns.name}`}>
      <Handle type="target" position={Position.Top} />
      <div className={css.nodeTitle} title={ns.name}>
        {ns.name}
      </div>
      <div className={css.nsStats}>
        <span>{ns.declCount} decls</span>
        <span>{ns.theoremCount} thm</span>
        <span>{ns.defCount} def</span>
      </div>
      {ns.flaggedCount > 0 && (
        <div className={css.flagRow}>
          <span className={`${css.flagChip} ${css.flagWarn}`}>{ns.flaggedCount} flagged</span>
        </div>
      )}
      <Handle type="source" position={Position.Bottom} />
    </div>
  );
}

const nodeTypes = { decl: DeclNode, ns: NamespaceCard };

function layoutDecls(
  decls: ForensicsNode[],
  rawEdges: ForensicsEdge[],
  focusIds: string[],
  selectedId: string | null,
): { nodes: Node[]; edges: Edge[] } {
  const d = new dagre.graphlib.Graph();
  d.setGraph({ rankdir: "TB", nodesep: 34, ranksep: 58 });
  d.setDefaultEdgeLabel(() => ({}));
  const focusSet = new Set(focusIds);
  const heightOf = (n: ForensicsNode) => DECL_H + (n.flags.length > 0 ? 22 : 0);

  for (const n of decls) {
    d.setNode(n.id, { width: DECL_W, height: heightOf(n) });
  }
  const nodeIds = new Set(decls.map((n) => n.id));
  const edges: Edge[] = [];
  const seen = new Set<string>();
  for (const e of rawEdges) {
    if (!nodeIds.has(e.from) || !nodeIds.has(e.to)) continue;
    const eid = `${e.from}->${e.to}:${e.kind}`;
    if (seen.has(eid)) continue;
    seen.add(eid);
    d.setEdge(e.from, e.to);
    const isBody = e.kind === "body";
    const color = isBody ? "#c27803" : "#2f6db5";
    edges.push({
      id: eid,
      source: e.from,
      target: e.to,
      label: isBody ? "body" : "stmt",
      labelStyle: { fontSize: 10, fill: color, fontWeight: 600 },
      labelBgStyle: { fill: "var(--bg)", fillOpacity: 0.85 },
      style: {
        stroke: color,
        strokeWidth: isBody ? 2 : 1.75,
        strokeDasharray: isBody ? "6 3" : undefined,
      },
      markerEnd: { type: MarkerType.ArrowClosed, color },
    });
  }
  dagre.layout(d);
  const nodes: Node[] = decls.map((n) => {
    const pos = d.node(n.id);
    const h = heightOf(n);
    return {
      id: n.id,
      type: "decl",
      position: { x: pos.x - DECL_W / 2, y: pos.y - h / 2 },
      data: { decl: n, focused: focusSet.has(n.id), selected: selectedId === n.id },
      draggable: false,
    };
  });
  return { nodes, edges };
}

function layoutNamespaces(
  overview: ForensicsNamespaceOverview,
  selectedNs: string | null,
): { nodes: Node[]; edges: Edge[] } {
  const d = new dagre.graphlib.Graph();
  d.setGraph({ rankdir: "TB", nodesep: 40, ranksep: 64 });
  d.setDefaultEdgeLabel(() => ({}));
  const topNodes = overview.nodes.slice(0, 60);
  const kept = new Set(topNodes.map((n) => n.name));
  for (const n of topNodes) {
    d.setNode(n.name, { width: NS_W, height: NS_H });
  }
  const edges: Edge[] = [];
  for (const e of overview.edges) {
    if (!kept.has(e.from) || !kept.has(e.to)) continue;
    d.setEdge(e.from, e.to);
    const total = e.statementCount + e.bodyCount;
    edges.push({
      id: `ns:${e.from}->${e.to}`,
      source: e.from,
      target: e.to,
      label: `${e.statementCount}s / ${e.bodyCount}b`,
      labelStyle: { fontSize: 10, fill: "var(--muted)" },
      labelBgStyle: { fill: "var(--bg)", fillOpacity: 0.85 },
      style: { stroke: "var(--accent)", strokeWidth: Math.min(4, 1 + Math.log2(1 + total)) },
      markerEnd: { type: MarkerType.ArrowClosed, color: "#2f6db5" },
    });
  }
  dagre.layout(d);
  const nodes: Node[] = topNodes.map((n) => {
    const pos = d.node(n.name);
    return {
      id: n.name,
      type: "ns",
      position: { x: pos.x - NS_W / 2, y: pos.y - NS_H / 2 },
      data: { ns: n, selected: selectedNs === n.name },
      draggable: false,
    };
  });
  return { nodes, edges };
}

export function DeclarationGraph({
  decls,
  edges: rawEdges,
  focusIds,
  selectedId,
  onSelect,
  onFocus,
}: {
  decls: ForensicsNode[];
  edges: ForensicsEdge[];
  focusIds: string[];
  selectedId: string | null;
  onSelect: (id: string) => void;
  onFocus: (id: string) => void;
}) {
  const laid = useMemo(
    () => layoutDecls(decls, rawEdges, focusIds, selectedId),
    [decls, rawEdges, focusIds, selectedId],
  );
  const [nodes, setNodes, onNodesChange] = useNodesState<Node>(laid.nodes);
  useEffect(() => setNodes(laid.nodes), [laid, setNodes]);

  if (!decls.length) {
    return <div className={css.emptyCanvas}>Pick a declaration on the left to inspect its dependency cone.</div>;
  }

  const graphKey = `${focusIds.join(",")}-${decls.length}-${rawEdges.length}`;
  return (
    <div className={css.canvasWrap} data-testid="forensics-decl-graph">
      <ReactFlow
        key={graphKey}
        nodes={nodes}
        edges={laid.edges}
        nodeTypes={nodeTypes}
        onNodesChange={onNodesChange}
        onNodeClick={(_ev, node) => onSelect(node.id)}
        onNodeDoubleClick={(_ev, node) => onFocus(node.id)}
        fitView
        nodesConnectable={false}
        nodesDraggable={false}
        minZoom={0.12}
      >
        <Background />
        <Controls showInteractive={false} />
        <MiniMap pannable zoomable />
      </ReactFlow>
    </div>
  );
}

export function NamespaceGraph({
  overview,
  selectedNs,
  onSelectNs,
}: {
  overview: ForensicsNamespaceOverview;
  selectedNs: string | null;
  onSelectNs: (ns: string) => void;
}) {
  const laid = useMemo(() => layoutNamespaces(overview, selectedNs), [overview, selectedNs]);
  const [nodes, setNodes, onNodesChange] = useNodesState<Node>(laid.nodes);
  useEffect(() => setNodes(laid.nodes), [laid, setNodes]);

  if (!overview.nodes.length) {
    return <div className={css.emptyCanvas}>No namespaces found.</div>;
  }

  return (
    <div className={css.canvasWrap} data-testid="forensics-ns-graph">
      <ReactFlow
        key={`ns-${overview.nodes.length}-${overview.edges.length}`}
        nodes={nodes}
        edges={laid.edges}
        nodeTypes={nodeTypes}
        onNodesChange={onNodesChange}
        onNodeClick={(_ev, node) => onSelectNs(node.id)}
        fitView
        nodesConnectable={false}
        nodesDraggable={false}
        minZoom={0.15}
      >
        <Background />
        <Controls showInteractive={false} />
        <MiniMap pannable zoomable />
      </ReactFlow>
    </div>
  );
}
