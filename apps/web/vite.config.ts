import viteReact from "@vitejs/plugin-react";
import { nitro } from "nitro/vite";
import { defineConfig } from "vite";
import { purescriptTanStackStart } from "vite-plugin-purescript-start";

export default defineConfig({
  plugins: [
    purescriptTanStackStart({
      pursOutputDir: "../../output-es",
      buildCommand: "./scripts/build",
      strict: { allow: ["Server.Image"] },
    }),
    nitro({
      preset: "vercel",
      vercel: {
        functions: {
          regions: ["dub1"],
        },
        config: {
          crons: [
            {
              path: "/api/cron",
              schedule: "0 0 * * *",
            },
          ],
        },
      },
    }),
    viteReact(),
  ],
});
