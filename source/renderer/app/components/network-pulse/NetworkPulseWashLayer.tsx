import React, { PureComponent } from 'react';
import { round2 } from './networkPulseBrush';
import { WASH, WASH_TILE_SIZE, washSkew } from './networkPulseWash';
import type { WashKind, WashShape } from './networkPulseWash';
import poolingTile from '../../assets/images/themes/dojo/wash-pooling.png';
import granulationTile from '../../assets/images/themes/dojo/wash-granulation.png';
import styles from './NetworkPulse.scss';

export type WashMark = {
  key: string;
  kind: WashKind;
  x: number;
  // The stroke's length and lean, which the wash follows.
  len: number;
  lean: number;
  shape: WashShape;
  // Arrived with the latest reading: its wash spreads from the line on a
  // layer of its own until the next reading.
  isFresh: boolean;
};

// A stroke's clean outline, placed, for the lift round it.
export type WashLift = {
  key: string;
  x: number;
  y: number;
  d: string;
};

type Props = {
  idPrefix: string;
  width: number;
  height: number;
  // The line both registers stand on.
  base: number;
  // The texture tiles' offset, so the texture under a mark moves with it.
  phase: number;
  marks: Array<WashMark>;
  lifts: Array<WashLift>;
};

type WashFilterProps = {
  id: string;
  x: number;
  y: number;
  width: number;
  height: number;
  phase: number;
  isHard: boolean;
};

const POOLING = '0 0 0 0 0  0 0 0 0 0  0 0 0 0 0  1 0 0 0 0';
const GRANULATION = '0 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0 0 0 9 0';

// Linear steps only, so the pigment keeps its colour. The pool's filter
// keeps a hard edge, lays the pooling tile over the wash so it is uneven
// inside, and collects a tide line inside the edge (the edge less a wider
// blur of itself). The bloom's only softens. Both settle the theme's
// granulation into the wash. Each tile lies wholly inside the filter region,
// or feTile would repeat a clipped tile.
function WashFilter({
  id,
  x,
  y,
  width,
  height,
  phase,
  isHard,
}: WashFilterProps) {
  return (
    <filter
      id={id}
      filterUnits="userSpaceOnUse"
      x={x}
      y={y}
      width={width}
      height={height}
      colorInterpolationFilters="sRGB"
    >
      {isHard ? (
        <>
          <feGaussianBlur in="SourceGraphic" stdDeviation="0.8" result="soft" />
          <feImage
            href={poolingTile}
            x={round2(x + phase)}
            y={y}
            width={WASH_TILE_SIZE}
            height={WASH_TILE_SIZE}
            preserveAspectRatio="none"
            result="poolingTexture"
          />
          <feTile in="poolingTexture" result="poolingTile" />
          <feColorMatrix
            in="poolingTile"
            type="matrix"
            values={POOLING}
            result="pool"
          />
          <feComposite in="soft" in2="pool" operator="in" result="pooled" />
          <feComposite
            in="soft"
            in2="pooled"
            operator="arithmetic"
            k2={0.5}
            k3={0.85}
            result="even"
          />
          <feGaussianBlur in="even" stdDeviation="2" result="wide" />
          <feComposite
            in="even"
            in2="wide"
            operator="arithmetic"
            k2={2.6}
            k3={-2.6}
            result="rim"
          />
          <feComposite
            in="even"
            in2="rim"
            operator="arithmetic"
            k2={1}
            k3={1}
            result="body"
          />
        </>
      ) : (
        <feGaussianBlur in="SourceGraphic" stdDeviation="3.4" result="body" />
      )}
      <feImage
        href={granulationTile}
        x={round2(x + phase)}
        y={y}
        width={WASH_TILE_SIZE}
        height={WASH_TILE_SIZE}
        preserveAspectRatio="none"
        result="granulationTexture"
      />
      <feTile in="granulationTexture" result="granulationTile" />
      <feColorMatrix
        in="granulationTile"
        type="matrix"
        values={GRANULATION}
        result="granulation"
      />
      <feComposite in="body" in2="granulation" operator="in" result="specks" />
      <feComposite
        in="body"
        in2="specks"
        operator="arithmetic"
        k2={1}
        k3={1.1}
      />
    </filter>
  );
}

// The watercolour wash behind the timeline's strokes. It follows the marks
// and measures nothing. All pools of a register are filtered as one layer,
// so pools that touch run together with one tide line round the outside;
// the registers are filtered apart, so ink and indigo meet at the line
// without mixing. Round each stroke the wash thins, as if the wet stroke had
// pushed the pigment back: the strokes' outlines, widened and blurred, are
// masked out of it. It re-renders only when its marks or width change.
export default class NetworkPulseWashLayer extends PureComponent<Props> {
  _layer(suffix: string, marks: Array<WashMark>) {
    const { idPrefix, width, height, base, phase, lifts } = this.props;
    const id = (name: string) => `${idPrefix}${name}${suffix}`;
    const url = (name: string) => `url(#${id(name)})`;
    const parts = {
      inkBlooms: [] as Array<React.ReactElement>,
      inkPools: [] as Array<React.ReactElement>,
      indigoBlooms: [] as Array<React.ReactElement>,
      indigoPools: [] as Array<React.ReactElement>,
    };
    marks.forEach(({ key, kind, x, len, lean, shape }) => {
      const isEndorser = kind === 'eb';
      // The wash leans with its stroke: a shear moves its top by the
      // stroke's lean. An endorser stroke's wash hangs, mirrored.
      const transform =
        `translate(${round2(x)} ${base})` +
        `${isEndorser ? ' scale(1 -1)' : ''}` +
        `${lean ? ` skewX(${round2(washSkew(lean, len))})` : ''}`;
      const bloom = (
        <g key={key} transform={transform} opacity={shape.opacity}>
          <path d={shape.bloom} />
        </g>
      );
      const pool = (
        <g key={key} transform={transform} opacity={shape.opacity}>
          <path d={shape.pool} />
          {shape.innerPool != null && (
            <path d={shape.innerPool} fillOpacity={WASH.innerPool} />
          )}
        </g>
      );
      if (isEndorser) {
        parts.indigoBlooms.push(bloom);
        parts.indigoPools.push(pool);
      } else {
        parts.inkBlooms.push(bloom);
        parts.inkPools.push(pool);
      }
    });
    const filters = (register: string, y: number, h: number) => (
      <>
        <WashFilter
          id={id(`${register}Soft`)}
          x={0}
          y={y}
          width={width}
          height={h}
          phase={phase}
          isHard={false}
        />
        <WashFilter
          id={id(`${register}Hard`)}
          x={0}
          y={y}
          width={width}
          height={h}
          phase={phase}
          isHard
        />
      </>
    );
    const register = (
      name: 'ink' | 'indigo',
      blooms: Array<React.ReactElement>,
      pools: Array<React.ReactElement>
    ) => (
      <g clipPath={WASH.clipAtLine ? url(`${name}Side`) : undefined}>
        <g
          className={name === 'ink' ? styles.washInk : styles.washIndigo}
          opacity={name === 'ink' ? WASH.inkBloom : WASH.indigoBloom}
          fillOpacity={WASH.fill}
          filter={url(`${name}Soft`)}
        >
          {blooms}
        </g>
        <g
          className={name === 'ink' ? styles.washInk : styles.washIndigo}
          opacity={name === 'ink' ? WASH.inkPool : WASH.indigoPool}
          fillOpacity={WASH.fill}
          filter={url(`${name}Hard`)}
        >
          {pools}
        </g>
      </g>
    );
    const hasLift = lifts.length > 0;
    return (
      <svg width={width} height={height} focusable="false">
        <defs>
          {filters('ink', 0, base + 8)}
          {filters('indigo', base - 8, height - base + 8)}
          {WASH.clipAtLine && (
            <>
              <clipPath id={id('inkSide')}>
                <rect x="0" y="0" width={width} height={base + 0.5} />
              </clipPath>
              <clipPath id={id('indigoSide')}>
                <rect
                  x="0"
                  y={base + 0.5}
                  width={width}
                  height={height - base}
                />
              </clipPath>
            </>
          )}
          {hasLift && (
            <>
              <filter
                id={id('lift')}
                x="-5%"
                y="-10%"
                width="110%"
                height="120%"
              >
                <feGaussianBlur stdDeviation={WASH.liftBlur} />
              </filter>
              <mask
                id={id('lifted')}
                maskUnits="userSpaceOnUse"
                x="0"
                y="0"
                width={width}
                height={height}
              >
                <rect width={width} height={height} fill="#fff" />
                <g
                  className={styles.washLift}
                  strokeWidth={WASH.liftWidth}
                  filter={url('lift')}
                >
                  {lifts.map((lift) => (
                    <path
                      key={lift.key}
                      transform={`translate(${round2(lift.x)} ${round2(
                        lift.y
                      )})`}
                      d={lift.d}
                    />
                  ))}
                </g>
              </mask>
            </>
          )}
        </defs>
        <g mask={hasLift ? url('lifted') : undefined}>
          {register('ink', parts.inkBlooms, parts.inkPools)}
          {register('indigo', parts.indigoBlooms, parts.indigoPools)}
        </g>
      </svg>
    );
  }

  render() {
    const { marks, base } = this.props;
    const settled = marks.filter(({ isFresh }) => !isFresh);
    const fresh = marks.filter(({ isFresh }) => isFresh);
    return (
      <>
        {this._layer('', settled)}
        {fresh.map((mark) => (
          // A new mark's wash spreads from the line on a composited layer of
          // its own, so its filters run once rather than on every frame.
          <div
            key={mark.key}
            className={styles.washFresh}
            style={{ transformOrigin: `${round2(mark.x)}px ${base}px` }}
          >
            {this._layer(mark.key, [mark])}
          </div>
        ))}
      </>
    );
  }
}
