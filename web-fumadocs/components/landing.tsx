"use client";

import AI from "@site/src/components/AI";
import ExampleApps from "@site/src/components/ExampleApps";
import Faq from "@site/src/components/Faq";
import FeaturesExplorer from "@site/src/components/FeaturesExplorer";
import Footer from "@site/src/components/Footer";
import Hero from "@site/src/components/Hero";
import HowItWorks from "@site/src/components/HowItWorks";
import Nav from "@site/src/components/Nav";
import Newsletter from "@site/src/components/Newsletter";
import NoLockIn from "@site/src/components/NoLockIn";
import OpenSaas from "@site/src/components/OpenSaas";
import Philosophy from "@site/src/components/Philosophy";
import Properties from "@site/src/components/Properties";
import Roadmap from "@site/src/components/Roadmap";
import ShippedWithWasp from "@site/src/components/ShippedWithWasp";
import Testimonials from "@site/src/components/Testimonials";
import Waspeteers from "@site/src/components/Waspeteers";
import VCBenchmark from "@site/src/components/vibeCoding/VCBenchmark";
import VCCodeComparison from "@site/src/components/vibeCoding/VCCodeComparison";
import VCExamples from "@site/src/components/vibeCoding/VCExamples";
import VCFAQ from "@site/src/components/vibeCoding/VCFAQ";
import VCFeatures from "@site/src/components/vibeCoding/VCFeatures";
import VCFinalCTA from "@site/src/components/vibeCoding/VCFinalCTA";
import VCHero from "@site/src/components/vibeCoding/VCHero";
import VCIncludedStrip from "@site/src/components/vibeCoding/VCIncludedStrip";
import VCTestimonials from "@site/src/components/vibeCoding/VCTestimonials";
import VCWhyWasp from "@site/src/components/vibeCoding/VCWhyWasp";
import VCWorkflow from "@site/src/components/vibeCoding/VCWorkflow";

export { Footer as SiteFooter };

export function LandingPage() {
  return (
    <div className="landing-page">
      <Nav />
      <main className="min-h-screen">
        <Hero />
        <Properties />
        <FeaturesExplorer />
        <AI />
        <HowItWorks />
        <NoLockIn />
        <ExampleApps />
        <ShippedWithWasp />
        <Testimonials />
        <Waspeteers />
        <Philosophy />
        <OpenSaas />
        <Newsletter />
        <Roadmap />
        <Faq />
      </main>
      <Footer />
    </div>
  );
}

export function VibeCodingPage() {
  return (
    <div className="landing-page">
      <Nav />
      <main className="min-h-screen divide-y divide-neutral-200">
        <VCHero />
        <VCIncludedStrip />
        <VCWhyWasp />
        <VCExamples />
        <VCTestimonials />
        <VCWorkflow />
        <VCBenchmark />
        <VCFeatures />
        <VCCodeComparison />
        <VCFAQ />
        <VCFinalCTA />
      </main>
      <Footer />
    </div>
  );
}
