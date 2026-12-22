import { useId, useRef, useState } from "react";

export function Hint({ term, children }: { term: string; children: string }) {
  const id = useId();
  const [position, place] = useState<{ left: number; top: number }>();
  const trigger = useRef<HTMLButtonElement>(null);
  const pinned = useRef(false);
  function show() {
    const box = trigger.current!.getBoundingClientRect();
    place({
      left: Math.max(8, Math.min(innerWidth - 304, box.left - 20)),
      top: box.bottom + 164 < innerHeight ? box.bottom : Math.max(6, box.top - 154),
    });
  }
  function close() {
    pinned.current = false;
    place(undefined);
  }
  return (
    <span
      className="hint-holder"
      onMouseLeave={() => {
        if (!pinned.current) close();
      }}
    >
      <button
        type="button"
        ref={trigger}
        aria-label={"Explain " + term}
        aria-describedby={position ? id : undefined}
        aria-expanded={!!position}
        onMouseEnter={show}
        onFocus={show}
        onBlur={close}
        onClick={() => {
          if (pinned.current) close();
          else {
            pinned.current = true;
            show();
          }
        }}
        onKeyDown={(e) => {
          if (e.key === "Escape" && position) {
            e.stopPropagation();
            e.preventDefault();
            close();
          }
        }}
      >
        ?
      </button>
      {position && (
        <span role="tooltip" className="hint-copy" id={id} style={position}>
          <b>{term}</b>
          {children}
        </span>
      )}
    </span>
  );
}
