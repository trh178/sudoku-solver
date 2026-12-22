import { GLYPH_SIZE } from "./cells";
import type { DigitReading } from "./recognition";

interface EncodedLayer {
  inputs: number;
  outputs: number;
  weights: string;
  biases: string;
}

export interface DigitModel {
  featureSize: number;
  classes: string;
  layers: EncodedLayer[];
}

function decodeFloats(encoded: string): Float32Array {
  const bytes = Uint8Array.from(atob(encoded), (character) => character.charCodeAt(0));
  const view = new DataView(bytes.buffer);
  return Float32Array.from({ length: bytes.length / 4 }, (_, index) => view.getFloat32(index * 4, true));
}

// Average the foreground coverage of each square in the normalized glyph.
export function glyphFeatures(pixels: Uint8ClampedArray, featureSize: number): Float32Array {
  const block = GLYPH_SIZE / featureSize;
  if (pixels.length !== GLYPH_SIZE ** 2 || !Number.isInteger(block) || block < 1) {
    throw new Error("Unexpected digit image dimensions.");
  }
  const features = new Float32Array(featureSize ** 2);
  for (let y = 0; y < GLYPH_SIZE; y++) {
    for (let x = 0; x < GLYPH_SIZE; x++) {
      const index = Math.floor(y / block) * featureSize + Math.floor(x / block);
      features[index] += (255 - pixels[y * GLYPH_SIZE + x]) / (255 * block ** 2);
    }
  }
  return features;
}

export function createDigitClassifier(model: DigitModel): (pixels: Uint8ClampedArray) => DigitReading {
  const layers = model.layers.map((layer) => ({
    ...layer,
    weights: decodeFloats(layer.weights),
    biases: decodeFloats(layer.biases),
  }));

  return (pixels) => {
    let values = glyphFeatures(pixels, model.featureSize);
    for (const [index, layer] of layers.entries()) {
      const output = new Float32Array(layer.biases);
      for (let input = 0; input < layer.inputs; input++) {
        for (let neuron = 0; neuron < layer.outputs; neuron++) {
          output[neuron] += values[input] * layer.weights[input * layer.outputs + neuron];
        }
      }
      if (index < layers.length - 1) {
        for (let neuron = 0; neuron < output.length; neuron++) output[neuron] = Math.max(0, output[neuron]);
      }
      values = output;
    }

    const maximum = Math.max(...values);
    const winner = values.indexOf(maximum);
    const denominator = values.reduce((sum, value) => sum + Math.exp(value - maximum), 0);
    return { text: model.classes[winner], confidence: 100 / denominator };
  };
}
