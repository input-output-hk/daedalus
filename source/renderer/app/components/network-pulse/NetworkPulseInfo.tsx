import React, { Component, createRef } from 'react';
import type { ReactNode } from 'react';
import SVGInline from 'react-svg-inline';
import { PopOver } from 'react-polymorph/lib/components/PopOver';
import infoIcon from '../../assets/images/info-icon.inline.svg';
import styles from './NetworkPulse.scss';

// The popover's text, set with the theme's pop-over tokens.
export const POPOVER_THEME = {
  '--rp-pop-over-font-size': '13px',
  '--rp-pop-over-line-height': '19px',
  '--rp-pop-over-padding': '12px 14px',
  '--rp-pop-over-border-radius': '4px',
  '--rp-pop-over-box-shadow': '0 1.5px 5px 0 rgba(0, 0, 0, 0.18)',
};

type Props = {
  // The button's accessible name, which also names the popover.
  label: string;
  children: ReactNode;
};

type State = {
  isOpen: boolean;
};

type PopOverInstance = {
  hide: () => void;
};

// A round info button that opens its explanation in a popover on click. The
// popover closes on a second click, a click outside it, or Escape, which
// returns focus to the button.
export default class NetworkPulseInfo extends Component<Props, State> {
  state = { isOpen: false };
  _button = createRef<HTMLButtonElement>();
  _instance: PopOverInstance | null = null;

  componentWillUnmount() {
    document.removeEventListener('keydown', this._onKeyDown);
  }

  _onShow = (instance: PopOverInstance) => {
    this._instance = instance;
    this.setState({ isOpen: true });
    document.addEventListener('keydown', this._onKeyDown);
  };

  _onHide = () => {
    this.setState({ isOpen: false });
    document.removeEventListener('keydown', this._onKeyDown);
  };

  _onKeyDown = (event: KeyboardEvent) => {
    if (event.key !== 'Escape' || !this._instance) return;
    event.preventDefault();
    this._instance.hide();
    if (this._button.current) this._button.current.focus();
  };

  render() {
    const { label, children } = this.props;
    return (
      <PopOver
        trigger="click"
        interactive
        placement="bottom"
        // 320 px of text inside the popover's padding.
        maxWidth={348}
        offset={[0, 10]}
        duration={0}
        // The button carries its own expanded state; the wrapper the
        // popover is attached to is not a control.
        aria={{ content: null, expanded: false }}
        onShow={this._onShow}
        onHide={this._onHide}
        themeVariables={POPOVER_THEME}
        contentClassName={styles.infoAnchor}
        content={
          <div className={styles.popover} role="dialog" aria-label={label}>
            {children}
          </div>
        }
      >
        <button
          type="button"
          className={styles.info}
          aria-label={label}
          aria-expanded={this.state.isOpen}
          ref={this._button}
        >
          <SVGInline svg={infoIcon} />
        </button>
      </PopOver>
    );
  }
}
