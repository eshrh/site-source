// @ts-check

(() => {
  /**
   * @typedef {{ x: number, y: number }} Point
   * @typedef {{ width: number, height: number }} Size
   * @typedef {{ text: string, barsToNext: number }} ScaleSpec
   * @typedef {{ text: string, barsToNext: number, pos: number }} Stop
   * @typedef {{ text: string, pos: number }} Marker
   * @typedef {{ pos: number, isOver?: boolean }} Box
   * @typedef {{
   *   pos: number,
   *   base: Point,
   *   tangent: Point,
   *   normal: Point,
   * }} Sample
   * @typedef {{
   *   labels: Marker[],
   *   segments: Marker[],
   * }} SeparatorTrack
   * @typedef {{
   *   svg: SVGSVGElement,
   *   guidePath: SVGPathElement,
   *   pathLength: number,
   *   meterStops: Stop[],
   *   meterMarkers: Marker[],
   *   scaleStartPos: number,
   *   scaleMidPos: number,
   *   meterBars: Box[],
   *   wattMarkers: Marker[],
   *   filterRow: SeparatorTrack,
   *   swrBars: Box[],
   *   swrMarkers: Marker[],
   *   signalLevels: {
   *     s1: number,
   *     s3: number,
   *     s5: number,
   *     s7: number,
   *     s9: number,
   *     db20: number,
   *     db40: number,
   *     db60: number,
   *   },
   *   initialSignalLevel: number,
   *   minSignalLevel: number,
   *   maxWanderSignalLevel: number,
   *   maxSignalLevel: number,
   *   meterBarNodes: SVGRectElement[],
   *   swrBarNodes: SVGRectElement[],
   * }} MeterModel
   * @typedef {{
   *   level: number,
   *   targetLevel: number,
   *   swrLevel: number,
   *   trendDirection: number,
   * }} MeterState
   * @typedef {{
   *   pathLength?: number,
   *   rotateLabels?: boolean,
   *   unitText?: string,
   *   unitPos?: number,
   *   unitTangentOffset?: number,
   *   labelClass?: (marker: Marker) => string,
   *   segmentClass?: (start: Marker, end: Marker) => string,
   *   startOverride?: (start: Marker, end: Marker) => number,
   * }} TrackOptions
   */

  const SVG_NS = "http://www.w3.org/2000/svg";
  const svg = document.getElementById("signal-meter-svg");

  if (!(svg instanceof SVGSVGElement)) {
    return;
  }

  const GUIDE_PATH_D = "M 100 200 Q 300 150 500 200";
  /** @type {ScaleSpec[]} */
  const METER_SCALE = [
    { text: "", barsToNext: 2 },
    { text: "1", barsToNext: 3 },
    { text: "3", barsToNext: 3 },
    { text: "5", barsToNext: 3 },
    { text: "7", barsToNext: 3 },
    { text: "9", barsToNext: 5 },
    { text: "20", barsToNext: 5 },
    { text: "40", barsToNext: 5 },
    { text: "60", barsToNext: 0 },
  ];
  /** @type {{ meterLabel: number, meterBar: number, watt: number, filter: number, swrBar: number, swrLabel: number }} */
  const TRACKS = {
    meterLabel: -15,
    meterBar: 15,
    watt: 45,
    filter: 70,
    swrBar: 90,
    swrLabel: 120,
  };
  /** @type {Size} */
  const BAR_SIZE = { width: 8, height: 18 };
  /** @type {Size} */
  const SWR_BAR_SIZE = { width: 10, height: 10 };
  const SWR_BAR_COUNT = 30;
  const SIDE_LABEL_OFFSET = -60;
  const UNIT_LABEL_OFFSET = 60;
  const REDUCED_MOTION = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  const PING_SAMPLE_INTERVAL_MS = REDUCED_MOTION ? 12000 : 6000;
  const PING_EASE = REDUCED_MOTION ? 0.55 : 0.7;
  const PROBE_URL = "/files/ping.txt";
  const PING_REFERENCE_MS = 40;
  const PING_OVER_RANGE_DB = 20;
  const PING_MIN_DB = -12;

  /** @type {MeterModel} */
  const model = buildModel(svg);
  /** @type {MeterState} */
  const state = {
    level: model.initialSignalLevel,
    targetLevel: model.initialSignalLevel,
    swrLevel: 4.8,
    trendDirection: 0,
  };

  mount();
  void initialize();

  /**
   * @returns {Promise<void>}
   */
  async function initialize() {
    const pingMs = await probePing();

    if (pingMs !== null) {
      const level = pingToSignalLevel(pingMs);
      state.level = level;
      state.targetLevel = level;
    }

    update();
    void samplePingLoop();
  }

  /**
   * @param {SVGSVGElement} root
   * @returns {MeterModel}
   */
  function buildModel(root) {
    const guidePath = createGuidePath(GUIDE_PATH_D);
    const pathLength = guidePath.getTotalLength();
    const meterStops = layoutStops(METER_SCALE);
    const meterMarkers = visibleMarkers(meterStops);
    const scaleStartPos = leadingBarPos(meterStops);
    const scaleMidPos = posForLabel(meterMarkers, "9");
    const scaleEndPos = meterStops[meterStops.length - 1].pos;
    const meterBars = buildMeterBars(meterStops, scaleMidPos);
    const wattMarkers = buildValueMarkers([0, 10, 25, 50, 100], scaleStartPos, 50, scaleMidPos);
    const filterRow = buildSeparatorTrack("FILTER", scaleStartPos, scaleMidPos, scaleEndPos);
    const swrBars = buildEvenBoxes(SWR_BAR_COUNT, scaleStartPos, scaleEndPos);
    const swrMarkers = buildSWRMarkers(scaleStartPos, scaleEndPos);
    const signalLevels = {
      s1: barIndexForPos(meterBars, posForLabel(meterMarkers, "1")),
      s3: barIndexForPos(meterBars, posForLabel(meterMarkers, "3")),
      s5: barIndexForPos(meterBars, posForLabel(meterMarkers, "5")),
      s7: barIndexForPos(meterBars, posForLabel(meterMarkers, "7")),
      s9: barIndexForPos(meterBars, posForLabel(meterMarkers, "9")),
      db20: barIndexForPos(meterBars, posForLabel(meterMarkers, "20")),
      db40: barIndexForPos(meterBars, posForLabel(meterMarkers, "40")),
      db60: barIndexForPos(meterBars, posForLabel(meterMarkers, "60")),
    };

    return {
      svg: root,
      guidePath,
      pathLength,
      meterStops,
      meterMarkers,
      scaleStartPos,
      scaleMidPos,
      meterBars,
      wattMarkers,
      filterRow,
      swrBars,
      swrMarkers,
      signalLevels,
      initialSignalLevel: signalLevels.s9,
      minSignalLevel: signalLevels.s7,
      maxWanderSignalLevel: signalLevels.db40,
      maxSignalLevel: meterBars.length,
      meterBarNodes: [],
      swrBarNodes: [],
    };
  }

  /**
   * @returns {void}
   */
  function mount() {
    model.svg.innerHTML = meterMarkup(state.level, state.swrLevel);
    model.meterBarNodes = collectBarNodes(".signal-meter-bars rect", model.meterBars.length);
    model.swrBarNodes = collectBarNodes(".signal-swr-bars rect", model.swrBars.length);
  }

  /**
   * @returns {void}
   */
  function step() {
    const previousLevel = state.level;
    state.level = clamp(
      lerp(state.level, state.targetLevel, PING_EASE),
      model.minSignalLevel,
      model.maxWanderSignalLevel,
    );
    state.trendDirection = Math.sign(state.targetLevel - previousLevel);

    const swrTarget = 3.8 + ((state.level / model.maxSignalLevel) * 2);
    state.swrLevel = clamp(lerp(state.swrLevel, swrTarget, 0.18), 2.8, 8.2);
  }

  /**
   * @returns {void}
   */
  function update() {
    const previewLevel = state.trendDirection > 0
      ? Math.min(state.level + 0.5, model.maxWanderSignalLevel)
      : state.level;

    updateBarNodes(model.meterBarNodes, model.meterBars, previewLevel);
    updateBarNodes(model.swrBarNodes, model.swrBars, state.swrLevel);
  }

  /**
   * @returns {Promise<void>}
   */
  async function samplePingLoop() {
    for (;;) {
      await delay(PING_SAMPLE_INTERVAL_MS);
      const pingMs = await probePing();

      if (pingMs !== null) {
        state.targetLevel = pingToSignalLevel(pingMs);
      }

      step();
      update();
    }
  }

  /**
   * @returns {Promise<number | null>}
   */
  async function probePing() {
    const start = performance.now();

    try {
      const response = await fetch(`${PROBE_URL}?t=${Date.now()}`, {
        cache: "no-store",
        credentials: "same-origin",
      });

      if (!response.ok) {
        return null;
      }

      await response.text();
      return performance.now() - start;
    } catch {
      return null;
    }
  }

  /**
   * @param {number} pingMs
   * @returns {number}
   */
  function pingToSignalLevel(pingMs) {
    const db = clamp(
      20 * Math.log10(PING_REFERENCE_MS / pingMs),
      PING_MIN_DB,
      PING_OVER_RANGE_DB,
    );

    if (db >= 0) {
      return lerp(model.signalLevels.s9, model.signalLevels.db40, db / PING_OVER_RANGE_DB);
    }

    return lerp(model.signalLevels.s7, model.signalLevels.s9, (db - PING_MIN_DB) / (0 - PING_MIN_DB));
  }

  /**
   * @param {number} signalLevel
   * @param {number} swrLevel
   * @returns {string}
   */
  function meterMarkup(signalLevel, swrLevel) {
    const sampleAt = (pos) => sampleArc(model.guidePath, model.pathLength, pos);
    const pointAt = (pos, trackOffset) => pointOnTrack(sampleAt(pos), trackOffset);
    const sideLabelAt = (pos, trackOffset, tangentOffset) =>
      tangentOffsetPoint(sampleAt(pos), trackOffset, tangentOffset);

    const meterLabelClass = (marker) =>
      marker.pos > model.scaleMidPos ? "label label-over" : "label";

    const meterSegmentClass = (_start, end) =>
      end.pos > model.scaleMidPos ? "connector connector-over" : "connector";

    const nodes = [
      ...renderTrack(
        model.meterMarkers,
        model.meterStops,
        TRACKS.meterLabel,
        pointAt,
        sampleAt,
        {
          unitText: "dB",
          unitPos: posForLabel(model.meterMarkers, "60"),
          unitTangentOffset: UNIT_LABEL_OFFSET,
          labelClass: meterLabelClass,
          segmentClass: meterSegmentClass,
          startOverride: () => leadingMeterStartPos(model.meterStops, BAR_SIZE.width, model.pathLength),
          pathLength: model.pathLength,
        },
      ),
      renderGroup(
        "signal-meter-bars",
        renderBars(model.meterBars, TRACKS.meterBar, BAR_SIZE, signalLevel, sampleAt),
      ),
      renderText(
        "label",
        sideLabelAt(posForLabel(model.meterMarkers, "1"), TRACKS.meterLabel, SIDE_LABEL_OFFSET),
        "S",
        sampleAt(posForLabel(model.meterMarkers, "1")),
      ),
      ...renderTrack(
        model.wattMarkers,
        model.wattMarkers,
        TRACKS.watt,
        pointAt,
        sampleAt,
        {
          unitText: "W",
          unitPos: model.wattMarkers[model.wattMarkers.length - 1].pos,
          unitTangentOffset: UNIT_LABEL_OFFSET,
          pathLength: model.pathLength,
        },
      ),
      ...renderTrack(
        model.filterRow.labels,
        model.filterRow.segments,
        TRACKS.filter,
        pointAt,
        sampleAt,
        {
          rotateLabels: false,
          pathLength: model.pathLength,
        },
      ),
      renderGroup(
        "signal-swr-bars",
        renderBars(model.swrBars, TRACKS.swrBar, SWR_BAR_SIZE, swrLevel, sampleAt),
      ),
      renderText(
        "label",
        sideLabelAt(model.scaleStartPos, TRACKS.swrBar, SIDE_LABEL_OFFSET),
        "SWR",
        sampleAt(model.scaleStartPos),
      ),
      ...renderTrackLabels(model.swrMarkers, TRACKS.swrLabel, sampleAt, undefined, true),
    ];

    return nodes.join("\n");
  }

  /**
   * @param {ScaleSpec[]} specs
   * @returns {Stop[]}
   */
  function layoutStops(specs) {
    let totalUnits = 0;

    for (const spec of specs.slice(0, -1)) {
      totalUnits += spec.barsToNext + 1;
    }

    let usedUnits = 0;
    return specs.map((spec, index) => {
      if (index > 0) {
        usedUnits += specs[index - 1].barsToNext + 1;
      }

      return { ...spec, pos: totalUnits === 0 ? 0 : usedUnits / totalUnits };
    });
  }

  /**
   * @param {Stop[]} stops
   * @returns {Marker[]}
   */
  function visibleMarkers(stops) {
    return stops
      .filter((stop) => stop.text !== "")
      .map((stop) => ({ text: stop.text, pos: stop.pos }));
  }

  /**
   * @param {number[]} values
   * @param {number} startPos
   * @param {number} anchorValue
   * @param {number} anchorPos
   * @returns {Marker[]}
   */
  function buildValueMarkers(values, startPos, anchorValue, anchorPos) {
    const posPerUnit = (anchorPos - startPos) / anchorValue;
    return values.map((value) => ({
      text: String(value),
      pos: startPos + (value * posPerUnit),
    }));
  }

  /**
   * @param {string} text
   * @param {number} startPos
   * @param {number} labelPos
   * @param {number} endPos
   * @returns {SeparatorTrack}
   */
  function buildSeparatorTrack(text, startPos, labelPos, endPos) {
    const label = { text, pos: labelPos };
    return {
      labels: [label],
      segments: [
        { text: "", pos: startPos },
        label,
        { text: "", pos: endPos },
      ],
    };
  }

  /**
   * @param {Stop[]} stops
   * @param {number} overStartPos
   * @returns {Box[]}
   */
  function buildMeterBars(stops, overStartPos) {
    const boxes = [];

    for (let index = 0; index < stops.length - 1; index += 1) {
      const start = stops[index];
      const end = stops[index + 1];

      for (let step = 1; step <= start.barsToNext; step += 1) {
        const pos = lerp(start.pos, end.pos, step / (start.barsToNext + 1));
        boxes.push({ pos, isOver: pos > overStartPos });
      }

      if (end.text !== "") {
        boxes.push({ pos: end.pos, isOver: end.pos > overStartPos });
      }
    }

    return boxes;
  }

  /**
   * @param {number} count
   * @param {number} startPos
   * @param {number} endPos
   * @returns {Box[]}
   */
  function buildEvenBoxes(count, startPos, endPos) {
    if (count <= 1) {
      return [{ pos: startPos }];
    }

    return Array.from({ length: count }, (_, index) => ({
      pos: lerp(startPos, endPos, index / (count - 1)),
    }));
  }

  /**
   * @param {number} startPos
   * @param {number} endPos
   * @returns {Marker[]}
   */
  function buildSWRMarkers(startPos, endPos) {
    return [
      { text: "1", value: 1 },
      { text: "1.5", value: 1.5 },
      { text: "2", value: 2 },
      { text: "3", value: 3 },
      { text: "∞", value: Infinity },
    ].map((spec) => ({
      text: spec.text,
      pos: swrPos(spec.value, startPos, endPos),
    }));
  }

  /**
   * @param {number} value
   * @param {number} startPos
   * @param {number} endPos
   * @returns {number}
   */
  function swrPos(value, startPos, endPos) {
    const amount = Number.isFinite(value) ? (value - 1) / (value + 1) : 1;
    return lerp(startPos, endPos, amount);
  }

  /**
   * @param {Marker[]} labels
   * @param {Marker[]} segments
   * @param {number} trackOffset
   * @param {(pos: number, trackOffset: number) => Point} pointAt
   * @param {(pos: number) => Sample} sampleAt
   * @param {TrackOptions} [options]
   * @returns {string[]}
   */
  function renderTrack(labels, segments, trackOffset, pointAt, sampleAt, options = {}) {
    const nodes = [
      ...renderTrackSegments(
        segments,
        trackOffset,
        pointAt,
        options.pathLength,
        options.segmentClass,
        options.startOverride,
      ),
      ...renderTrackLabels(
        labels,
        trackOffset,
        sampleAt,
        options.labelClass,
        options.rotateLabels !== false,
      ),
    ];

    if (
      options.unitText &&
      options.unitPos !== undefined &&
      options.unitTangentOffset !== undefined
    ) {
      nodes.push(
        renderText(
          "label unit",
          tangentOffsetPoint(sampleAt(options.unitPos), trackOffset, options.unitTangentOffset),
          options.unitText,
          sampleAt(options.unitPos),
        ),
      );
    }

    return nodes;
  }

  /**
   * @param {Marker[]} markers
   * @param {number} trackOffset
   * @param {(pos: number, trackOffset: number) => Point} pointAt
   * @param {number | undefined} pathLength
   * @param {((start: Marker, end: Marker) => string) | undefined} segmentClass
   * @param {((start: Marker, end: Marker) => number) | undefined} startOverride
   * @returns {string[]}
   */
  function renderTrackSegments(markers, trackOffset, pointAt, pathLength, segmentClass, startOverride) {
    const nodes = [];

    for (let index = 0; index < markers.length - 1; index += 1) {
      const start = markers[index];
      const end = markers[index + 1];
      const startPos = index === 0 && startOverride ? startOverride(start, end) : start.pos;
      const trimmedStart = start.text ? startPos + textGapPos(start.text, pathLength) : startPos;
      const trimmedEnd = end.text ? end.pos - textGapPos(end.text, pathLength) : end.pos;

      nodes.push(
        renderPath(
          segmentClass ? segmentClass(start, end) : "connector",
          trackSegmentPath(trimmedStart, trimmedEnd, (pos) => pointAt(pos, trackOffset)),
        ),
      );
    }

    return nodes;
  }

  /**
   * @param {Marker[]} markers
   * @param {number} trackOffset
   * @param {(pos: number) => Sample} sampleAt
   * @param {((marker: Marker) => string) | undefined} labelClass
   * @param {boolean | undefined} rotateLabels
   * @returns {string[]}
   */
  function renderTrackLabels(markers, trackOffset, sampleAt, labelClass, rotateLabels) {
    return markers.map((marker) => {
      const sample = sampleAt(marker.pos);
      return renderText(
        labelClass ? labelClass(marker) : "label",
        pointOnTrack(sample, trackOffset),
        marker.text,
        rotateLabels ? sample : undefined,
      );
    });
  }

  /**
   * @param {Box[]} boxes
   * @param {number} trackOffset
   * @param {Size} size
   * @param {number} litLevel
   * @param {(pos: number) => Sample} sampleAt
   * @returns {string[]}
   */
  function renderBars(boxes, trackOffset, size, litLevel, sampleAt) {
    return boxes.map((box, index) => {
      const sample = sampleAt(box.pos);
      return renderRect(
        barClass(box, index, litLevel),
        pointOnTrack(sample, trackOffset),
        size,
        rectRotation(sample.normal),
      );
    });
  }

  /**
   * @param {SVGRectElement[]} nodes
   * @param {Box[]} boxes
   * @param {number} litLevel
   * @returns {void}
   */
  function updateBarNodes(nodes, boxes, litLevel) {
    nodes.forEach((node, index) => {
      node.setAttribute("class", barClass(boxes[index], index, litLevel));
    });
  }

  /**
   * @param {string} selector
   * @param {number} expectedCount
   * @returns {SVGRectElement[]}
   */
  function collectBarNodes(selector, expectedCount) {
    const nodes = Array.from(model.svg.querySelectorAll(selector));

    if (nodes.length !== expectedCount || nodes.some((node) => !(node instanceof SVGRectElement))) {
      throw new Error(`Expected ${expectedCount} rects for ${selector}.`);
    }

    return nodes;
  }

  /**
   * @param {Box} box
   * @param {number} index
   * @param {number} litLevel
   * @returns {string}
   */
  function barClass(box, index, litLevel) {
    const state = lightState(litLevel, index);
    const classes = ["bar"];

    if (state === "full") {
      classes.push("bar-lit");
    } else if (state === "half") {
      classes.push("bar-half");
    }

    if (box.isOver && state !== "off") {
      classes.push("bar-over");
    }

    return classes.join(" ");
  }

  /**
   * @param {number} litLevel
   * @param {number} index
   * @returns {"off" | "half" | "full"}
   */
  function lightState(litLevel, index) {
    if (litLevel >= index + 1) {
      return "full";
    }

    if (litLevel > index) {
      return "half";
    }

    return "off";
  }

  /**
   * @param {string} className
   * @param {string} d
   * @returns {string}
   */
  function renderPath(className, d) {
    return `<path class="${className}" d="${d}" fill="none"/>`;
  }

  /**
   * @param {string} className
   * @param {Point} point
   * @param {string} content
   * @param {Sample | undefined} sample
   * @returns {string}
   */
  function renderText(className, point, content, sample) {
    const transform = sample
      ? ` transform="rotate(${fmt(textRotation(sample.tangent))} ${fmt(point.x)} ${fmt(point.y)})"`
      : "";
    return `<text class="${className}" x="${fmt(point.x)}" y="${fmt(point.y)}"${transform}>${content}</text>`;
  }

  /**
   * @param {string} className
   * @param {Point} center
   * @param {Size} size
   * @param {number} rotation
   * @returns {string}
   */
  function renderRect(className, center, size, rotation) {
    const x = center.x - (size.width / 2);
    const y = center.y - (size.height / 2);
    return [
      `<rect`,
      `  class="${className}"`,
      `  x="${fmt(x)}"`,
      `  y="${fmt(y)}"`,
      `  width="${size.width}"`,
      `  height="${size.height}"`,
      `  transform="rotate(${fmt(rotation)} ${fmt(center.x)} ${fmt(center.y)})"`,
      `/>`,
    ].join("\n");
  }

  /**
   * @param {string} className
   * @param {string[]} nodes
   * @returns {string}
   */
  function renderGroup(className, nodes) {
    return [`<g class="${className}">`, ...nodes, `</g>`].join("\n");
  }

  /**
   * @param {number} startPos
   * @param {number} endPos
   * @param {(pos: number) => Point} pointAt
   * @returns {string}
   */
  function trackSegmentPath(startPos, endPos, pointAt) {
    const span = Math.max(0, endPos - startPos);
    const steps = Math.max(4, Math.ceil(span * 40));
    const commands = [];

    for (let step = 0; step <= steps; step += 1) {
      const point = pointAt(lerp(startPos, endPos, step / steps));
      commands.push(`${step === 0 ? "M" : "L"} ${fmt(point.x)} ${fmt(point.y)}`);
    }

    return commands.join(" ");
  }

  /**
   * @param {Stop[]} meterStops
   * @returns {number}
   */
  function leadingBarPos(meterStops) {
    return lerp(meterStops[0].pos, meterStops[1].pos, 1 / (meterStops[0].barsToNext + 1));
  }

  /**
   * @param {Stop[]} meterStops
   * @param {number} barWidth
   * @param {number} pathLength
   * @returns {number}
   */
  function leadingMeterStartPos(meterStops, barWidth, pathLength) {
    return leadingBarPos(meterStops) - ((barWidth / 2) / pathLength);
  }

  /**
   * @param {Marker[]} markers
   * @param {string} label
   * @returns {number}
   */
  function posForLabel(markers, label) {
    const marker = markers.find((item) => item.text === label);

    if (!marker) {
      throw new Error(`Unknown meter label: ${label}`);
    }

    return marker.pos;
  }

  /**
   * @param {{ pos: number }[]} bars
   * @param {number} pos
   * @returns {number}
   */
  function barIndexForPos(bars, pos) {
    let bestIndex = 0;
    let bestDistance = Infinity;

    bars.forEach((bar, index) => {
      const distance = Math.abs(bar.pos - pos);
      if (distance < bestDistance) {
        bestIndex = index;
        bestDistance = distance;
      }
    });

    return bestIndex;
  }

  /**
   * @param {SVGPathElement} guidePath
   * @param {number} pathLength
   * @param {number} pos
   * @returns {Sample}
   */
  function sampleArc(guidePath, pathLength, pos) {
    const length = pathLength * pos;
    const delta = 0.5;
    const base = pathPoint(guidePath, length);
    const before = pathPoint(guidePath, clamp(length - delta, 0, pathLength));
    const after = pathPoint(guidePath, clamp(length + delta, 0, pathLength));
    const tangent = unit(sub(after, before));
    const normal = outwardNormal(tangent);
    return { pos, base, tangent, normal };
  }

  /**
   * @param {SVGPathElement} guidePath
   * @param {number} length
   * @returns {Point}
   */
  function pathPoint(guidePath, length) {
    const point = guidePath.getPointAtLength(length);
    return { x: point.x, y: point.y };
  }

  /**
   * @param {Sample} sample
   * @param {number} trackOffset
   * @returns {Point}
   */
  function pointOnTrack(sample, trackOffset) {
    return add(sample.base, scale(sample.normal, trackOffset));
  }

  /**
   * @param {Sample} sample
   * @param {number} trackOffset
   * @param {number} tangentOffset
   * @returns {Point}
   */
  function tangentOffsetPoint(sample, trackOffset, tangentOffset) {
    return add(pointOnTrack(sample, trackOffset), scale(sample.tangent, tangentOffset));
  }

  /**
   * @param {string} d
   * @returns {SVGPathElement}
   */
  function createGuidePath(d) {
    const path = document.createElementNS(SVG_NS, "path");
    path.setAttribute("d", d);
    path.setAttribute("fill", "none");
    path.setAttribute("stroke", "none");
    return path;
  }

  /**
   * @returns {number}
   */
  /**
   * @param {number} ms
   * @returns {Promise<void>}
   */
  function delay(ms) {
    return new Promise((resolve) => {
      window.setTimeout(resolve, ms);
    });
  }

  /**
   * @param {string} text
   * @param {number} pathLength
   * @returns {number}
   */
  function textGapPos(text, pathLength) {
    return textGap(text) / pathLength;
  }

  /**
   * @param {string} text
   * @returns {number}
   */
  function textGap(text) {
    if (text === "FILTER") {
      return 18 + (text.length * 6);
    }

    return 12 + (text.replace(/\s+/g, "").length * 6);
  }

  /**
   * @param {Point} a
   * @param {Point} b
   * @returns {Point}
   */
  function add(a, b) {
    return { x: a.x + b.x, y: a.y + b.y };
  }

  /**
   * @param {Point} a
   * @param {Point} b
   * @returns {Point}
   */
  function sub(a, b) {
    return { x: a.x - b.x, y: a.y - b.y };
  }

  /**
   * @param {Point} point
   * @param {number} amount
   * @returns {Point}
   */
  function scale(point, amount) {
    return { x: point.x * amount, y: point.y * amount };
  }

  /**
   * @param {Point} point
   * @returns {Point}
   */
  function unit(point) {
    const length = Math.hypot(point.x, point.y);
    return { x: point.x / length, y: point.y / length };
  }

  /**
   * @param {number} value
   * @param {number} min
   * @param {number} max
   * @returns {number}
   */
  function clamp(value, min, max) {
    return Math.min(max, Math.max(min, value));
  }

  /**
   * @param {Point} tangent
   * @returns {Point}
   */
  function outwardNormal(tangent) {
    const normal = { x: -tangent.y, y: tangent.x };
    return normal.y >= 0 ? normal : scale(normal, -1);
  }

  /**
   * @param {Point} normal
   * @returns {number}
   */
  function rectRotation(normal) {
    return ((Math.atan2(normal.y, normal.x) * 180) / Math.PI) - 90;
  }

  /**
   * @param {Point} tangent
   * @returns {number}
   */
  function textRotation(tangent) {
    return (Math.atan2(tangent.y, tangent.x) * 180) / Math.PI;
  }

  /**
   * @param {number} start
   * @param {number} end
   * @param {number} amount
   * @returns {number}
   */
  function lerp(start, end, amount) {
    return start + ((end - start) * amount);
  }

  /**
   * @param {number} value
   * @returns {string}
   */
  function fmt(value) {
    return value.toFixed(2);
  }
})();
