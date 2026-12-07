// "Chug Tracker": every chug owed this season (a position player started at 0
// or less), one card each, and which have been redeemed.
import type { Metadata } from "next";
import { getChugs } from "@/lib/chugs";
import redeemedJson from "@/data/chug-redeemed.json";
import ChugTracker, { type Redeemed } from "./ChugTracker";

export const metadata: Metadata = {
  title: "Chug Tracker",
  description: "Every chug owed in the GFFL this season, and which ones have been paid.",
};

export default function ChugTrackerPage() {
  const data = getChugs();
  // the list as of this build; the page reads the live one when it opens
  const redeemed = ((redeemedJson as { redeemed?: Redeemed }).redeemed ?? {}) as Redeemed;
  return <ChugTracker data={data} builtRedeemed={redeemed} />;
}
