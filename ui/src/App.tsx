import { useEffect, useState } from "react";
import { Link, NavLink, Navigate, Route, Routes } from "react-router-dom";
import Context from "./views/Context";
import Forensics from "./views/Forensics";
import GoalBoard from "./views/GoalBoard";
import Ideas from "./views/Ideas";
import Knowledge from "./views/Knowledge";
import Learn from "./views/Learn";
import LiveSession from "./views/LiveSession";
import NewProject from "./views/NewProject";
import Reader from "./views/Reader";
import Runlog from "./views/Runlog";
import Runs from "./views/Runs";
import Session from "./views/Session";
import Sessions from "./views/Sessions";
import Settings from "./views/Settings";
import Writeups from "./views/Writeups";

type Conn = "checking" | "connected" | "signed out" | "offline";

function usePing(): Conn {
  const [state, setState] = useState<Conn>("checking");
  useEffect(() => {
    fetch("/api/ping", { credentials: "same-origin" })
      .then((r) => setState(r.ok ? "connected" : r.status === 401 ? "signed out" : "offline"))
      .catch(() => setState("offline"));
  }, []);
  return state;
}

function Bar() {
  const link = usePing();
  return (
    <header className="bar">
      <Link to="/sessions" className="brand">
        Fisher
      </Link>
      <nav>
        <NavLink to="/sessions">Sessions</NavLink>
        <NavLink to="/read">Read</NavLink>
        <NavLink to="/search">Search</NavLink>
        <NavLink to="/forensics">Forensics</NavLink>
        <NavLink to="/knowledge">Knowledge</NavLink>
        <NavLink to="/ideas">Ideas</NavLink>
        <NavLink to="/writeups">Writeups</NavLink>
        <NavLink to="/runs">Runs</NavLink>
        <NavLink to="/runlog">Run log</NavLink>
        <NavLink to="/learn">Learn</NavLink>
        <NavLink to="/settings">Settings</NavLink>
      </nav>
      <span className="conn" data-testid="link" data-state={link}>
        {link === "connected" ? "" : `Server: ${link}`}
      </span>
      {link === "signed out" && <span className="conn">Open the URL that fisher ui printed to sign in.</span>}
    </header>
  );
}

function NotFound() {
  return (
    <main>
      <h1>Not found</h1>
      <p>
        <Link to="/sessions">Back to the sessions</Link>
      </p>
    </main>
  );
}

export default function App() {
  return (
    <>
      <Bar />
      <Routes>
        <Route path="/" element={<Navigate to="/sessions" replace />} />
        <Route path="/sessions" element={<Sessions />} />
        <Route path="/new" element={<NewProject />} />
        <Route path="/new/:id" element={<NewProject />} />
        <Route path="/session/:id" element={<Session />} />
        <Route path="/live/:id" element={<LiveSession />} />
        <Route path="/context/:id" element={<Context />} />
        <Route path="/search" element={<GoalBoard />} />
        <Route path="/search/:run" element={<GoalBoard />} />
        <Route path="/read" element={<Reader />} />
        <Route path="/forensics" element={<Forensics />} />
        <Route path="/knowledge" element={<Knowledge />} />
        <Route path="/ideas" element={<Ideas />} />
        <Route path="/writeups" element={<Writeups />} />
        <Route path="/runs" element={<Runs />} />
        <Route path="/runs/:bench" element={<Runs />} />
        <Route path="/runlog" element={<Runlog />} />
        <Route path="/runlog/:id" element={<Runlog />} />
        <Route path="/learn" element={<Learn />} />
        <Route path="/settings" element={<Settings />} />
        <Route path="*" element={<NotFound />} />
      </Routes>
    </>
  );
}
