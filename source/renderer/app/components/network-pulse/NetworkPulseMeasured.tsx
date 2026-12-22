import React, { Component, createRef } from 'react';
import type { ReactNode } from 'react';

// SVG ids (gradients, clip paths, filters, masks) must be unique in the
// document, so each instance takes its own prefix.
let nextId = 0;
export const pulseIdPrefix = (): string => {
  nextId += 1;
  return `networkPulse${nextId}`;
};

type MeasuredProps = {
  className?: string;
  // The width to draw at until the element has been measured.
  defaultWidth: number;
  children: (width: number) => ReactNode;
};

type MeasuredState = {
  width: number;
};

// Marks are drawn at the pixel width of their element, so text in them
// keeps its size; the width is measured and kept in state.
export class Measured extends Component<MeasuredProps, MeasuredState> {
  state = { width: this.props.defaultWidth };
  _element = createRef<HTMLDivElement>();
  _observer: ResizeObserver | null = null;

  componentDidMount() {
    this._measure();
    if (typeof ResizeObserver !== 'undefined' && this._element.current) {
      this._observer = new ResizeObserver(this._measure);
      this._observer.observe(this._element.current);
    } else window.addEventListener('resize', this._measure);
  }

  componentWillUnmount() {
    if (this._observer) this._observer.disconnect();
    else window.removeEventListener('resize', this._measure);
  }

  _measure = () => {
    const element = this._element.current;
    const width = element ? element.clientWidth : 0;
    if (width > 0 && width !== this.state.width) this.setState({ width });
  };

  render() {
    const { className, children } = this.props;
    return (
      <div className={className} ref={this._element}>
        {children(this.state.width)}
      </div>
    );
  }
}
